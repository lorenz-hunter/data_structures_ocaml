open List 

type 'a selected =
  | Null_s
  | Head_s of 'a selected ref * 'a
  | Node_s of 'a selected ref * 'a

type 'a graph =
  | Null_g
  | Head_g of ('a graph ref) list ref * ('a * int) * 'a selected ref
  | Node_g of ('a graph ref) list ref * ('a * int) * 'a selected ref

val new_graph : 'a * int -> 'a graph ref 

val new_node : 'a * int -> 'a graph ref

val getlist : 'a graph ref -> ('a graph ref) list ref

val getpair : 'a graph ref -> 'a * int

val getsel : 'a graph ref -> 'a selected ref

val connect : 'a graph ref -> 'a graph ref -> 'a graph 

val disconnect : 'a graph ref -> 'a graph ref -> 'a graph 

val size : ?memos:(('a graph ref) list ref) -> 'a graph ref -> int

val traverse_to : ?memos:'a graph ref List.list ref -> 'a graph ref -> int -> 'a graph 

val select : 'a graph ref -> unit

val is_selected_linear : 'a graph ref -> bool (*any functions can use 'selected' of a graph to determine which nodes to operate on.*)
