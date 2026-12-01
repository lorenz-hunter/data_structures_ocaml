(*Singly linked.*)

type 'a stdlist = 'a list

(*'a list ref can be thought of as a node from here on out*)
type 'a list =
  | Null
  | Head of 'a list ref * 'a
  | Node of 'a list ref * 'a
  | Head_2 of 'a list ref * 'a list ref
  | Node_2 of 'a list ref * 'a list ref 

type 'a any = V of 'a | L of 'a list ref

val getnext : 'a any -> 'a any 

val getv : 'a any -> 'a

val null_node : unit -> 'a any

val new_stub : 'a -> 'a any

val new_list : 'a any -> 'a -> 'a any

val new_node : 'a any -> 'a -> 'a any

(*Distinguishes between 'a and 'a list ref*)
val append : 'a any -> 'a any -> 'a any

val size : 'a any -> int

(*Distinguishes between 'a and 'a list ref (search_2)*)
val search : 'a any -> int -> 'a any

(*Distinguishes betweel 'a and 'a list ref*)
val exists : 'a any -> 'a any -> bool

(*Distinguishes between 'a and 'a list ref*)
val insert : 'a any -> 'a any -> int -> 'a any

val remove : 'a any -> int -> 'a any 

val extend : 'a any -> 'a any -> 'a any 

val reverse : 'a any -> 'a any 

val partition : 'a any -> int -> 'a any 

val search_2 : 'a any -> int -> 'a any