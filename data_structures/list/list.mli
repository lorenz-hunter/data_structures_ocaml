(*Singly linked.*)

type 'a stdlist = 'a list

(*'a list ref can be thought of as a node from here on out*)
type 'a list =
  | Null
  | Head of 'a list ref * 'a
  | Node of 'a list ref * 'a
  | Head_2 of 'a list ref * 'a list ref
  | Node_2 of 'a list ref * 'a list ref

val getnext : 'a list ref -> 'a list ref 

val getnext_2 : 'a list ref -> 'a list ref

val getv : 'a list ref -> 'a

val null_node : unit -> 'a list ref

val new_stub : 'a -> 'a list ref

val new_list : 'a list ref -> 'a -> 'a list ref

val new_node : 'a list ref -> 'a -> 'a list ref

val append : 'a -> 'a list ref -> 'a list ref

val size : 'a list ref -> int

val search : 'a list ref -> int -> 'a

val exists : 'a -> 'a list ref -> bool

val insert : 'a list ref -> 'a -> int -> 'a list ref

val remove : 'a list ref -> int -> 'a list ref 

val extend : 'a list ref -> 'a list ref -> 'a list ref 

val reverse : 'a list ref -> 'a list ref 

val partition : 'a list ref -> int -> 'a list ref 

val search_2 : 'a list ref -> int -> 'a list ref 