module type S = sig
  type ic
  type oc

  type 'a m
  val return : 'a -> 'a m
  val (let*) : 'a m -> ('a -> 'b m) -> 'b m

  val really_input : ic -> bytes -> int -> int -> unit m
  val output_bytes : oc -> bytes -> unit m
  val flush : oc -> unit m
end

module Direct = struct
  type ic = in_channel
  type oc = out_channel

  type 'a m = 'a
  let return = Fun.id
  let (let*) x f = f x

  let really_input = really_input
  let output_bytes = output_bytes
  let flush = flush
end
