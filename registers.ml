type word = int (** 16-bit word *)

type address = I of word
(** raw zero-based address, not to be confused with PLC addresses like 40001 *)

type empty = |

let absurd : empty -> 'a = function _ -> .

type ('read, 'write) table =
  | Discrete_inputs : (bool, empty) table
  | Coils : (bool, bool) table
  | Input_registers : (word, empty) table
  | Holding_registers : (word, word) table
  (** Each table has a read and a write type.
      The compiler prevents you from writing values of the [empty] type. *)

let plc_address : type r w. (r, w) table -> address -> int = fun t (I ofs) ->
  match t with
  | Coils -> 1 + ofs
  | Discrete_inputs -> 10001 + ofs
  | Input_registers -> 30001 + ofs
  | Holding_registers -> 40001 + ofs

module type M = sig
  (** FIXME race conditions for multiple reads/writes and mask_write_register *)
  type 'a m
  val read : ('r, _) table -> address -> 'r m
  val write : (_, 'w) table -> address -> 'w -> unit m
  val id : unit -> Id.t m
end

type range = {
  start: address;
  count: word;
}

type file = word (** valid range: 1-0xffff, but 1-10 for legacy equipment *)
