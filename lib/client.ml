open Registers

module type S = sig
  (** see 5.1 Public Function Code Definition, p. 11 *)
  type 'a m

  type 'a t
  val create : in_channel -> out_channel -> ([< `Serial | `TCP] as 'a) -> 'a t

  type 'a r = ('a, Protocol.e * string) result
  (** ['a r] is either a response ['a],
      or an error along with the raw response. *)

  (* TODO extract more info in the error case? *)

  include Registers.M with type 'a m := 'a r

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

  val read_device_identification : _ t -> Id.t r

  val read_fifo_queue : _ t -> address -> word list r

  val read_file_record : _ t -> (file * range) list -> string r
  val write_file_record : _ t -> (file * address * word list) -> unit r

  val read_exception_status : [`Serial] t -> char r
  val diagnostic : [`Serial] t -> 'a d -> 'a (* FIXME à la printf, but with r *)
  val get_com_event_counter : [`Serial] t -> (bool * word) r

  type receive_event = {
    communication_error: bool;
    character_overrun: bool;
    listen_only: bool;
    broadcast: bool;
  }

  type exc =
    | Read
    | Server_abort
    | Server_busy
    | Server_program_NAK

  type send_event = {
    exc: exc option;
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
    event_count: words;
    message_count: word;
    events: event list; (** most recent first *)
  }
  val get_com_event_log : [`Serial] t -> log r

  val report_server_id : [`Serial] t -> (string * bool) r
end

module Make (IO : IO.S) : S with type 'a m := 'a IO.m = struct
  type 'a t = {
    mode: 'a; (* TODO *)
    oc: out_channel;
  }
end
