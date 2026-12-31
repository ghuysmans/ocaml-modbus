type word = int (** 16-bit word *)

type address = I of word
(** raw zero-based address, not to be confused with indices like 40001, etc. *)

type empty = |

let absurd : empty -> 'a = function _ -> .

type ('read, 'write) table =
  | Discrete_inputs : (bool, empty) table
  | Coils : (bool, bool) table
  | Input_registers : (word, empty) table
  | Holding_registers : (word, word) table
  (** Each table has a read and a write type.
      The compiler prevents you from writing values of the [empty] type. *)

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
