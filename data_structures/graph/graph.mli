(*Graph is undirected and connected.*)
open Your_list

type 'a graph =
  | Null_g
  | Head_g of ('a graph ref) sll ref * ('a * int) * ('a graph ref * int) 
  | Node_g of ('a graph ref) sll ref * ('a * int) * ('a graph ref * int)
  
val none_selected : unit -> 'a graph ref * int

val new_graph : 'a * int -> 'a graph ref

val new_node : 'a * int -> 'a graph ref

val getsll : 'a graph ref -> ('a graph ref) sll ref

val getpair : 'a graph ref -> 'a * int

val getsel : 'a graph ref -> 'a graph ref * int 

val connect : 'a graph ref -> 'a graph ref -> unit

val is_adj : 'a graph ref -> ('a graph ref) sll ref -> bool

val index_g : ?acc:int -> ('a graph ref) sll ref -> 'a graph ref -> int

val disconnect : 'a graph ref -> 'a graph ref -> unit

val size : ?memos:(('a graph ref) sll ref) -> 'a graph ref -> int

val traverse_to : ?memos:('a graph ref) sll ref -> 'a graph ref -> int -> 'a graph

(*val exists_g : ?memos:(('a graph ref) sll ref) -> 'a graph ref -> 'a graph ref -> bool*)