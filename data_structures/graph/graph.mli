open List 

type 'a selected = (*just like 'a list*)
  | Null
  | Head of 'a selected ref * 'a
  | Node of 'a selected ref * 'a

type 'a graph =
  | Null
  | Head of ('a graph) list ref * ('a * int) * 'a selected
  | Node of ('a graph) list ref * ('a * int) * 'a selected

val getlist : 'a graph -> ('a graph) list ref

val gettup : 'a graph -> 'a * int

val getsel : 'a graph -> 'a selected

val connect : 'a graph -> 'a graph -> 'a graph 

val disconnect : 'a graph -> 'a graph -> 'a graph 

val size : 'a graph -> int

val is_in : 'a graph -> 'a * int -> bool

val traverse_to : 'a graph -> int -> 'a graph 

val select : 'a graph -> 'a graph -> unit

val is_selected_linear : 'a graph -> bool (*any functions can use 'selected' of a graph to determine which nodes to operate on.*)
