open Server

module F : Machine.SIMPLE_FUNCTIONS = struct
  let read_discrete_input _ = failwith "TODO r discrete"
  let read_coil _ = failwith "TODO r coil"
  let write_coil _ _ = ()
  let read_input_register _ = failwith "TODO r input"
  let read_holding_register (Registers.I address) = address
  let write_holding_register _ _ = ()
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
    | Error (_, s) ->
      Printf.eprintf "? ";
      for i = 0 to String.length s - 1 do
        Printf.eprintf " %02x" (Char.code s.[i])
      done;
      Printf.eprintf "\n";
  done


let () =
  let host, port = "localhost", "502" in (* TODO *)
  let open Unix in
  match getaddrinfo host port [AI_PASSIVE; AI_SOCKTYPE SOCK_STREAM] with
  | [] -> Printf.eprintf "getaddrinfo failed\n"
  | {ai_addr; _} :: _ -> Unix.establish_server handle ai_addr
