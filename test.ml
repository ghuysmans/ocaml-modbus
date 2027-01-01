open Modbus
open Server

module F : Machine.SIMPLE = struct
  let illegal addr = raise (E (Illegal_data_address addr))
  let read_discrete_input = illegal
  let read_coil = illegal
  let write_coil addr _ = illegal addr
  let read_input_register = illegal

  let mem = Array.make 100 0
  let read_holding_register (Registers.I addr) = mem.(addr)
  let write_holding_register (Registers.I addr) x = mem.(addr) <- x

  let id = Machine.Dummy.id
end

module M = Machine.Make (F)

let handle ic oc =
  let module S = Make (IO.Direct) (M) in
  let c = S.create ic oc in
  while true do
    match S.parse_tcp c with
    | Ok req ->
      S.reply_tcp c req;
      Printf.printf "ok\n%!"
    | Error (e, ~raw_request) ->
      begin match e with
        | `Error (Invalid_protocol p) -> Printf.eprintf "proto=%d? " p
        | `Error Unexpected_trailing_data -> Printf.eprintf "trailing! "
        | `Error (Invalid_length len) -> Printf.eprintf "len=%d! " len
        | `Exception ({payload = {code = W code; _}; _} as exn) ->
          Printf.eprintf "exn=%d! " (Char.code (char_of_code code));
          S.report_tcp c exn
      end;
      for i = 0 to String.length raw_request - 1 do
        Printf.eprintf " %02x" (Char.code raw_request.[i])
      done;
      Printf.eprintf "\n%!";
  done


let () =
  let host, port = "localhost", "502" in (* TODO *)
  let open Unix in
  match getaddrinfo host port [AI_PASSIVE; AI_SOCKTYPE SOCK_STREAM] with
  | [] -> Printf.eprintf "getaddrinfo failed\n"
  | {ai_addr; _} :: _ -> Unix.establish_server handle ai_addr
