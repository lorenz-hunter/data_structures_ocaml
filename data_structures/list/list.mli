(*This is the directory upon which all others depend.*)
(*Singly linked.*)

type 'a stdlist = 'a list

type 'a list =
  | Null
  | Head of 'a list * 'a
  | Node of 'a list * 'a 

val getnext : 'a list -> 'a list

val getv : 'a list -> 'a

val new_list : 'a -> 'a list

val append : 'a -> 'a list -> 'a list

val size : 'a list -> int

val search : 'a list -> int -> 'a

val exists : 'a -> 'a list -> bool

val insert : 'a list -> 'a -> int -> 'a list 

val remove : 'a list -> int -> 'a list 

val extend : 'a list -> 'a list -> 'a list 

val reverse : 'a list -> 'a list 

val partition : 'a list -> int -> 'a list list