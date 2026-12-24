(*Singly linked.*)

type 'a sll =
  | Null
  | Head of 'a sll ref * 'a
  | Node of 'a sll ref * 'a
  | Head_2 of 'a sll ref * 'a sll ref
  | Node_2 of 'a sll ref * 'a sll ref 

type 'a any = V of 'a | L of 'a sll ref

val is_identical : 'a sll ref -> 'a sll ref -> bool

val any_v : 'a any -> 'a

val any_l : 'a any -> 'a sll ref

val getnext : 'a sll ref -> 'a sll ref 

val getv : 'a sll ref -> 'a any

val typ : 'a sll ref -> bool

val null_node : unit -> 'a sll ref 

val new_stub : 'a any -> 'a sll ref

val new_sll : 'a sll ref -> 'a any -> 'a sll ref 

val new_node : 'a sll ref -> 'a any -> 'a sll ref 

val append : 'a any -> 'a sll ref -> 'a sll ref 

val size : 'a sll ref -> int

val search : 'a sll ref -> int -> 'a any

val exists : 'a any -> 'a sll ref -> bool

val insert : 'a sll ref -> 'a any -> int -> 'a sll ref 

val remove : 'a sll ref -> int -> 'a sll ref 

val extend : 'a sll ref -> 'a sll ref -> 'a sll ref 

val reverse : 'a sll ref -> 'a sll ref 

val partition : 'a sll ref -> int -> 'a sll ref 

val iter : 'a sll ref -> ('a -> unit) -> unit

val index : ?acc:int -> 'a sll ref -> 'a any -> int