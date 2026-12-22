(*Singly linked.*)

type 'a stdlist = 'a list

type 'a list =
  | Null
  | Head of 'a list ref * 'a
  | Node of 'a list ref * 'a
  | Head_2 of 'a list ref * 'a list ref
  | Node_2 of 'a list ref * 'a list ref 

type 'a any = V of 'a | L of 'a list ref

val is_identical : 'a list ref -> 'a list ref -> bool

val any_v : 'a any -> 'a

val any_l : 'a any -> 'a list ref

val getnext : 'a list ref -> 'a list ref 

val getv : 'a list ref -> 'a any

val typ : 'a list ref -> bool

val null_node : unit -> 'a list ref 

val new_stub : 'a any -> 'a list ref

val new_list : 'a list ref -> 'a any -> 'a list ref 

val new_node : 'a list ref -> 'a any -> 'a list ref 

val append : 'a any -> 'a list ref -> 'a list ref 

val size : 'a list ref -> int

val search : 'a list ref -> int -> 'a any

val exists : 'a any -> 'a list ref -> bool

val insert : 'a list ref -> 'a any -> int -> 'a list ref 

val remove : 'a list ref -> int -> 'a list ref 

val extend : 'a list ref -> 'a list ref -> 'a list ref 

val reverse : 'a list ref -> 'a list ref 

val partition : 'a list ref -> int -> 'a list ref 

val iter : 'a list ref -> ('a -> unit) -> unit

val index : ?acc:int -> 'a list ref -> 'a any -> int