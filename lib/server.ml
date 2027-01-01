open Registers

module Machine = struct
  module type S = sig
    (** A machine that responds to Modbus requests.
        Functions (except {id}) can throw {E} to be reported to the client. *)
    (* FIXME race conditions for multiple reads/writes and mask_write_register *)
    type 'a m
    val read : ('r, _) table -> address -> 'r m
    val write : (_, 'w) table -> address -> 'w -> unit m
    val id : unit -> Id.t m
  end

  module Dummy : S with type 'a m := 'a = struct
    let read : type r w. (r, w) table -> address -> r = fun t _a ->
      match t with
      | Discrete_inputs -> false
      | Coils -> false
      | Input_registers -> 0
      | Holding_registers -> 0

    let write t address x = ignore (t, address, x)

    let id () = {
      Id.vendor_name = "Dummy";
      product_code = "DMY";
      major_minor_revision = "1.0.0";
      vendor_url = None;
      product_name = None;
      model_name = None;
      user_application_name = None;
      reserved = Bytes.unsafe_of_string "";
      private_objects = Bytes.unsafe_of_string "";
    }
  end

  module type SIMPLE = sig
    (** Simple functions (except {id}) can throw {E} to be reported to the client. *)
    val read_discrete_input : address -> bool
    val read_coil : address -> bool
    val write_coil : address -> bool -> unit
    val read_input_register : address -> word
    val read_holding_register : address -> word
    val write_holding_register : address -> word -> unit
    val id : unit -> Id.t
  end

  module Make (F : SIMPLE) : S with type 'a m := 'a = struct
    let read : type r w. (r, w) table -> address -> r = fun t ->
      match t with
      | Discrete_inputs -> F.read_discrete_input
      | Coils -> F.read_coil
      | Input_registers -> F.read_input_register
      | Holding_registers -> F.read_holding_register

    let write : type r w. (r, w) table -> address -> w -> unit = fun t a x ->
      match t with
      | Discrete_inputs -> absurd x
      | Coils -> F.write_coil a x
      | Input_registers -> absurd x
      | Holding_registers -> F.write_holding_register a x

    let id = F.id
  end
end

type err =
  | Invalid_protocol of word
  | Invalid_length of word
  | Unexpected_trailing_data

type 'exn exn_or_error =
  [`Exception of 'exn | `Error of err] * raw_request:string

open Protocol

exception E of [`U] code
(** {Machine.S} can raise exceptions with user codes. *)

let char_of_code : type a. a code -> char = function
  | Illegal_function -> '\001'
  | Illegal_data_address _ -> '\002'
  | Illegal_data_value -> '\003'
  | Server_device_failure -> '\004'
  | Acknowledge -> '\005'
  | Server_device_busy -> '\006'
  | Memory_parity_error -> '\008'
  | Path_unavailable -> '\010'
  | Target_device_failed_to_respond -> '\011'

module type S = sig
  type ic
  type oc
  type 'a m

  type 'a t
  val create : ic -> oc -> 'a t

  val parse_tcp :
    [`TCP] t ->
    ([< `TCP] req_pdu mbap, exn_pdu mbap exn_or_error) result m

  val reply_tcp : [`TCP] t -> [< `TCP] req_pdu mbap -> unit m

  val report_tcp : [`TCP] t -> exn_pdu mbap -> unit m
end

module Make (IO : IO.S) (M : Machine.S with type 'a m := 'a) : S
with type ic := IO.ic and type oc := IO.oc
and type 'a m := 'a IO.m =
struct
  open IO

  type 'a t = {
    ic: ic;
    ib: bytes;
    ob: Buffer.t;
    oc: oc;
  }

  let create ic oc = {
    ic;
    ib = Bytes.make 260 '\000';
    ob = Buffer.create 50;
    oc;
  }

  let parse_tcp {ic; ib; _} =
    let* () = really_input ic ib 0 7 in
    let transaction_id = Bytes.get_int16_be ib 0 in
    let proto = Bytes.get_int16_be ib 2 in
    let length = Bytes.get_int16_be ib 4 in
    let unit_id = Bytes.get ib 6 in
    if proto <> 0 then
      let raw_request = Bytes.sub_string ib 0 7 in (* FIXME misleading label *)
      return (Error (`Error (Invalid_protocol proto), ~raw_request))
    else if length = 0 || length > 253 then
      let raw_request = Bytes.sub_string ib 0 7 in (* FIXME *)
      return (Error (`Error (Invalid_length length), ~raw_request))
    else (
      let* () = really_input ic ib 7 (length - 1) in
      let cur = ref 7 in
      let char () =
        incr cur;
        Bytes.get ib (!cur - 1)
        (* In case of buffer overrun, we could throw an OCaml exception,
           but let's simply crash. There's no exception to send anyway.
           The client will just timeout. *)
      in
      let word () =
        let hi = Char.code (char ()) in
        let lo = Char.code (char ()) in
        hi lsl 8 lor lo
      in
      let function_code = char () in
      let raw_request () = Bytes.sub_string ib 0 (length + 6) in
      let ok_if_eot fn =
        if !cur = length + 6 then
          return (Ok {transaction_id; unit_id; payload = {function_code; fn}})
        else
          return (Error (`Error Unexpected_trailing_data
                        , ~raw_request:(raw_request ())))
      in
      let exception E of w in
      try
        let bit () =
          match word () with
          | 0 -> false
          | 0xff00 -> true
          | _ -> raise (E (W Illegal_data_value))
        in
        let bits n =
          let rec f (acc, rem) n rl =
            match rem, n with
            | _, 0 -> List.rev rl
            | 0, _ -> f (Char.code (char ()), 8) n rl
            | _, _ -> f (acc lsr 1, rem - 1) (n - 1) ((acc land 1 = 1) :: rl)
          in
          if n > 0 then f (Char.code (char ()), 8) n []
          else raise (E (W Illegal_data_value))
        in
        let range () =
          let start = I (word ()) in
          let count = word () in
          if count > 0 then {start; count}
          else raise (E (W Illegal_data_value))
        in
        match function_code with
        | '\001' ->
          let r = range () in
          ok_if_eot (Read (Coils, r))
        | '\002' ->
          let r = range () in
          ok_if_eot (Read (Discrete_inputs, r))
        | '\003' ->
          let r = range () in
          ok_if_eot (Read (Holding_registers, r))
        | '\004' ->
          let r = range () in
          ok_if_eot (Read (Input_registers, r))
        | '\005' ->
          let addr = I (word ()) in
          let x = bit () in
          ok_if_eot (Write (Coils, addr, [x], ~many:false))
        | '\006' ->
          let addr = I (word ()) in
          let x = word () in
          ok_if_eot (Write (Holding_registers, addr, [x], ~many:false))
        | '\015' ->
          let r = range () in
          let bytes = Char.code (char ()) in
          ignore bytes; (* TODO check, exception 3 otherwise *)
          let l = bits r.count in
          ok_if_eot (Write (Coils, r.start, l, ~many:true))
        | '\016' ->
          let r = range () in
          let bytes = Char.code (char ()) in
          if bytes = 2 * r.count then
            let l = Seq.init r.count (fun _ -> word ()) |> List.of_seq in
            ok_if_eot (Write (Holding_registers, r.start, l, ~many:true))
          else
            raise (E (W Illegal_data_value))
        | _ ->
          raise (E (W Illegal_function))
      with E code ->
        let e = {transaction_id; unit_id; payload = {function_code; code}} in
        return (Error (`Exception e, ~raw_request:(raw_request ())))
    )

  (* TODO parse_serial *)

  let report_tcp' {ob; oc; _} pos_length fc code =
    Buffer.add_char ob Char.(chr (code fc lor 0x80));
    Buffer.add_char ob (char_of_code code);
    let buf = Buffer.to_bytes ob in
    Bytes.set_int16_be buf pos_length (Buffer.length ob - pos_length - 2 + 1);
    (* unit_id is covered by the length *)
    let* () = output_bytes oc buf in
    flush oc

  let report_tcp ({ob; _} as t) (exn : exn_pdu mbap) =
    Buffer.clear ob;
    Buffer.add_int16_be ob exn.transaction_id;
    Buffer.add_int16_be ob 0;
    let pos_length = Buffer.length ob in Buffer.add_int16_be ob 0;
    Buffer.add_char ob exn.unit_id;
    match exn.payload.code with
    | W code -> report_tcp' t pos_length exn.payload.function_code code

  let reply_tcp ({ob; oc; _} as t) req =
    Buffer.clear ob;
    Buffer.add_int16_be ob req.transaction_id;
    Buffer.add_int16_be ob 0;
    let pos_length = Buffer.length ob in Buffer.add_int16_be ob 0;
    Buffer.add_char ob req.unit_id;
    if req.unit_id <> '\001' && req.unit_id <> '\xff' then
      (* TODO generalize Machine.S, so we can drop report_tcp' *)
      report_tcp' t pos_length req.payload.function_code Target_device_failed_to_respond
    else (
      Buffer.add_char ob req.payload.function_code;
      let acc = ref 0 in
      let packed = ref 0 in
      let add_bit x =
        acc := !acc lsr 1 lor (if x then 0x80 else 0);
        incr packed;
        if !packed = 8 then (
          Buffer.add_char ob (Char.unsafe_chr !acc);
          packed := 0;
          acc := 0
        )
      in
      let add : type r w. (r, w) table -> r -> unit = fun t x ->
        match t with
        | Discrete_inputs -> add_bit x
        | Coils -> add_bit x
        | Input_registers -> Buffer.add_int16_be ob x
        | Holding_registers -> Buffer.add_int16_be ob x
      in
      let read t {start = I start; count} =
        for i = start to start + count - 1 do
          add t (M.read t (I i))
        done;
        if !packed > 0 then
          Buffer.add_char ob (Char.unsafe_chr (!acc lsr (8 - !packed)))
      in
      let write t (I start) =
        List.iteri (fun i x -> M.write t (I (start + i)) x)
      in
      try
        match req.payload.fn with
        | Read (t, r) ->
          let pos_bytes = Buffer.length ob in Buffer.add_char ob '\000';
          read t r;
          let buf = Buffer.to_bytes ob in
          Bytes.set_int8 buf pos_bytes (Buffer.length ob - pos_bytes - 1);
          Bytes.set_int16_be buf pos_length (Buffer.length ob - pos_length - 1);
          let* () = output_bytes oc buf in
          flush oc
        | Write (t, I start, ~many, l) ->
          write t (I start) l;
          Buffer.add_int16_be ob start;
          let value : type r w. (r, w) table -> w -> int = fun t x ->
            if many then
              List.length l
            else
              match t with
              | Discrete_inputs -> absurd x
              | Coils -> if x then 0xff00 else 0
              | Input_registers -> absurd x
              | Holding_registers -> x
          in
          Buffer.add_int16_be ob (value t (List.hd l));
          let buf = Buffer.to_bytes ob in
          Bytes.set_int16_be buf pos_length (Buffer.length ob - pos_length - 1);
          let* () = output_bytes oc buf in
          flush oc
        | Write_read (start, l, r) ->
          let t = Holding_registers in
          write t start l;
          let pos_bytes = Buffer.length ob in Buffer.add_char ob '\000';
          read t r;
          let buf = Buffer.to_bytes ob in
          Bytes.set_int8 buf pos_bytes (Buffer.length ob - pos_bytes - 1);
          Bytes.set_int16_be buf pos_length (Buffer.length ob - pos_length - 1);
          let* () = output_bytes oc buf in
          flush oc
        | Mask_write (I addr, ~set, ~keep) ->
          let t = Holding_registers in
          let x = M.read t (I addr) in
          M.write t (I addr) (x land keep lor (set land lnot keep));
          Buffer.add_int16_be ob addr;
          Buffer.add_int16_be ob keep;
          Buffer.add_int16_be ob set;
          let buf = Buffer.to_bytes ob in
          Bytes.set_int16_be buf pos_length (Buffer.length ob - pos_length - 1);
          let* () = output_bytes oc buf in
          flush oc
      with e ->
        let code =
          match e with
          | E code -> code
          | _ ->
            Printf.eprintf "Modbus server: %s\n%!" (Printexc.to_string e);
            Server_device_failure
        in
        report_tcp t {
          transaction_id = req.transaction_id;
          unit_id = req.unit_id;
          payload = {code = W code; function_code = req.payload.function_code}
        }
    )
end
