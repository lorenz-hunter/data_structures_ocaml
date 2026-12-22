(*Graph is undirected and connected.*)
open Your_list 

type 'a graph =
  | Null_g
  | Head_g of ('a graph ref) list ref * ('a * int) * ('a graph ref * int) 
  | Node_g of ('a graph ref) list ref * ('a * int) * ('a graph ref * int)
  
val none_selected : unit -> 'a graph ref * int

val new_graph : 'a * int -> 'a graph ref 

val new_node : 'a * int -> 'a graph ref

val getlist : 'a graph ref -> ('a graph ref) list ref

val getpair : 'a graph ref -> 'a * int

val getsel : 'a graph ref -> 'a graph ref * int 

val connect : 'a graph ref -> 'a graph ref -> unit (*this should be unit. change things to fit this*)

val disconnect : 'a graph ref -> 'a graph ref -> unit (*this should be unit. change things to fit this*)

val size : ?memos:(('a graph ref) list ref) -> 'a graph ref -> int

val traverse_to : ?memos:('a graph ref) list ref -> 'a graph ref -> int -> 'a graph

