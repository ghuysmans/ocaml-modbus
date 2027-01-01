open Registers
open Protocol

let parse_code = function
  | '\001' -> Some Illegal_function
  | '\002' -> Some (Illegal_data_address (I (-1))) (* FIXME *)
  | '\003' -> Some Illegal_data_value
  | '\004' -> Some Server_device_failure
  | '\005' -> Some Acknowledge
  | '\006' -> Some Server_device_busy
  | '\008' -> Some Memory_parity_error
  | '\010' -> Some Path_unavailable
  | '\011' -> Some Target_device_failed_to_respond
  | _ -> None

module type C = sig
  type 'a m
  type 'a t

  type 'a r

  (** {1 Public Functions} *)
  (** see 5.1 {i Public Function Code Definition}, p. 11 *)

  (** {2 Data Access} *)

  val read_discrete_inputs : _ t -> range -> bool list r
  val read_coils : _ t -> range -> bool list r
  val write_single_coil : _ t -> address -> bool -> unit r
  val write_multiple_coils : _ t -> address -> bool list -> unit r
  val read_input_register : _ t -> address -> word r
  val read_holding_registers : _ t -> range -> word list r
  val write_single_register : _ t -> address -> word -> unit r
  val write_multiple_registers : _ t -> address -> word list -> unit r
  val read_write_multiple_registers : _ t -> address -> word list -> range -> word list r
  val mask_write_register : _ t -> address -> and_mask:word -> or_mask:word -> unit r

  val read_fifo_queue : _ t -> address -> word list r

  val read_file_record : _ t -> (file * range) list -> string r
  val write_file_record : _ t -> (file * address * word list) -> unit r

  (** {3 Generic I/O} *)
  include M
  with type ('a, 'b) f := 'a t -> 'b
  and type 'a m := 'a m

  (** {2 Diagnostics} *)

  val read_exception_status : [`Serial] t -> char r
  val return_query_data : [`Serial] t -> word -> word r
  val restart_communications_option : [`Serial] t -> clear_log:bool -> unit r
  val change_ascii_input_delimiter : [`Serial] t -> char -> unit r

  val force_listen_only_mode : [`Serial] t -> unit r
  (* TODO type state, hidden equality? *)

  val clear_counter_and_diagnostic_register : [`Serial] t -> unit r
  val return_bus_message_count : [`Serial] t -> word r
  val return_bus_communication_error_count : [`Serial] t -> word r
  val return_bus_exception_error_count : [`Serial] t -> word r
  val return_server_message_count : [`Serial] t -> word r
  val return_server_no_response_count : [`Serial] t -> word r
  val return_server_nak_count : [`Serial] t -> word r
  val return_server_busy_count : [`Serial] t -> word r
  val return_bus_character_overrun_count : [`Serial] t -> word r
  val clear_overrun_counter_and_flag : [`Serial] t -> unit r
  val get_com_event_counter : [`Serial] t -> (bool * word) r
  val get_com_event_log : [`Serial] t -> log r
  val report_server_id : [`Serial] t -> (string * run:bool) r

  val read_device_identification : _ t -> Id.t r (* FIXME wrong *)
end

module type S = sig
  type ic
  type oc
  type 'a m

  type 'a t
  val create : ic -> oc -> 'a t

  (* TODO
  include C
  with type 'a t := 'a t
  and type 'a m := 'a m
  and type 'a r := ('a, w * raw_response:string) result

  module Listen_only : C
  with type 'a t := 'a t
  and type 'a m := 'a m
  and type _ r := unit
  *)
end

module Make (IO : IO.S) : S
with type ic := IO.ic and type oc := IO.oc
and type 'a m := 'a IO.m = struct
  open IO

  type 'a t = {
    ob: Buffer.t;
    oc: oc;
    ic: ic;
    ib: bytes;
  }

  let create ic oc = {
    ob = Buffer.create 50;
    oc;
    ic;
    ib = Bytes.make 260 '\000';
  }
end
