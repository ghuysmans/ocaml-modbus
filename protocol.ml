open Registers

type 'a fn =
  | Read : _ table * range -> _ fn
  | Write : ((_, 'w) table * address * 'w list * many:bool) -> _ fn
  | Write_read : address * word list * range -> _ fn
  | Mask_write : (address * set:word * keep:word) -> _ fn
  | Illegal : char -> _ fn (** internal use *)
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

type 'a req = {
  transaction_id: word;
  unit_id: char;
  function_code: char;
  fn: 'a fn;
}

type code =
  | Illegal_function of char (** not implemented, wrong state... *)
  | Illegal_data_address of address (** invalid base+length combination *)
  | Illegal_data_value (** error in a complex command (not application-level) *)
  | Server_device_failure
  | Acknowledge (** long processing required, check Poll Program Complete *)
  | Server_device_busy (** long processing, try again later *)
  | Memory_parity_error (** extended file area failed a consistency check *)
  | Gateway_path_unavailable of char (** gateway misconfigured or overloaded *)
  | Gateway_target_device_failed_to_respond of char (** device not present *)

type e = {
  fn: char;
  code: code;
}
