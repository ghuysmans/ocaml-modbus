open Registers

type 'a fn =
  | Read : _ table * range -> _ fn
  | Write : ((_, 'w) table * address * 'w list * many:bool) -> _ fn
  | Write_read : address * word list * range -> _ fn
  | Mask_write : (address * set:word * keep:word) -> _ fn
  (* TODO test
  | Read_fifo_queue : address -> _ fn
  | Read_device_identification : _ fn
  | Read_file_record : (string * string) -> _ fn
  | Write_file_record : (string * string * string) -> _ fn
  | Read_exception_status : [`Serial] fn
  | Diagnostic : [`Serial] fn
  | Get_com_event_counter : [`Serial] fn
  | Get_com_event_log : [`Serial] fn
  | Report_server_id : [`Serial] fn *)

type 'a mbap = {
  transaction_id: word;
  unit_id: char;
  payload: 'a;
}

type 't code =
  | Illegal_function : [> `U] code (** not implemented, wrong state... *)
  | Illegal_data_address : address -> [> `U] code (** invalid base+length combination *)
  | Illegal_data_value : [> `S] code (** error in a complex command (not application-level) *)
  | Server_device_failure : [> `U] code
  | Acknowledge : [> `S] code (** long processing required, check Poll Program Complete *)
  | Server_device_busy : [> `S] code (** long processing, try again later *)
  | Memory_parity_error : [> `S] code (** extended file area failed a consistency check *)
  | Path_unavailable : [> `G] code (** gateway misconfigured or overloaded *)
  | Target_device_failed_to_respond : [> `G] code (** device not present *)

type w = W : _ code -> w (** existential wrapper for {!exn_pdu} *)

type exn_pdu = {
  function_code: char;
  code: w;
}

type 'a req_pdu = {
  function_code: char;
  fn: 'a fn;
}

module type M = sig
  (** A machine that responds to Modbus requests. *)
  type ('a, 'b) f (** function wrapper around ['b] with a parameter ['a] *)

  type 'a m
  (* FIXME race conditions for multiple reads/writes and mask_write_register *)
  val read : ('a, ('r, _) table -> address -> 'r m) f
  val write : ('a, (_, 'w) table -> address -> 'w -> unit m) f

  val id : ('a, unit -> Id.t m) f
end

type receive_event = {
  communication_error: bool;
  character_overrun: bool;
  listen_only: bool;
  broadcast: bool;
}

type send_event_exc =
  | Read
  | Server_abort
  | Server_busy
  | Server_program_NAK

type send_event = {
  exc: send_event_exc option;
  write_timeout: bool;
  listen_only: bool;
}

type event =
  | Receive of receive_event
  | Send of send_event
  | Entered_listen_only
  | Initiated_communication_restart

type log = {
  status: bool;
  event_count: word;
  message_count: word;
  events: event list; (** most recent first *)
}
