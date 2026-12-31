(*Graph is undirected and connected. Every node must have unique state.*)
open Your_list

type 'a graph =
  | Null_g
  | Head_g of ('a graph ref) sll ref * ('a * int) * ('a graph ref) sll ref 
  | Node_g of ('a graph ref) sll ref * ('a * int) * ('a graph ref) sll ref
  
val none_selected : unit -> ('a graph ref) sll ref

val new_graph : 'a * int -> 'a graph ref

val new_node : 'a * int -> 'a graph ref

val getsll : 'a graph ref -> ('a graph ref) sll ref

val getpair : 'a graph ref -> 'a * int

val getsel : 'a graph ref -> ('a graph ref) sll ref

val is_head : 'a graph ref -> bool

val is_node : 'a graph ref -> bool

(*Rule: There can only be one `Head_g` per graph.*)
val connect : 'a graph ref -> 'a graph ref -> unit

(*This shouldn't be here. It should be a feature of `Your_list.exists`.*)
val is_in : 'a graph ref -> ('a graph ref) sll ref -> bool

(*This shouldn't really be here. It should be a feature of `Your_list.index`.*)
val index_g : ?acc:int -> ('a graph ref) sll ref -> 'a graph ref -> int

val disconnect : 'a graph ref -> 'a graph ref -> unit

val size : ?memos:(('a graph ref) sll ref) -> 'a graph ref -> int

(*This shouldn't really be here. It should be in `Your_list`.*)
val filter : ?acc:(('a graph ref) sll ref) -> ?memos:(('a graph ref) sll ref) -> ('a graph ref) sll ref -> ('a graph ref) sll ref

val traverse_to : ?memos:('a graph ref) sll ref -> ?row:('a graph ref) sll ref -> 'a graph ref -> 'a * int -> 'a graph

(*val exists_g : ?memos:(('a graph ref) sll ref) -> 'a graph ref -> 'a graph ref -> bool*)