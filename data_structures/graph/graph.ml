open List

type 'a graph =
  | Null_g
  | Head_g of 'a graph list * ('a * int) * 'a selected 
  | Node_g of 'a graph list * ('a * int) * 'a selected 

let getnode g i =
  match g with
  | Null_g -> failwith "getnode: null node"
  | Head_g l, _, _
  | Node_g l, _, _ -> search l i
  
let gettup g =
  match g with
  | Null_g -> failwith "gettup: null node"
  | Head_g _, pair, _
  | Node_g _, pair, _ -> pair 

let getsel g =
  match g with
  | Null_g -> failwith "getsel: null node"
  | Head_g _, _, cur 
  | Node_g _, _, cur -> cur 

let connect n1 n2 =
  match n1 with
  | Null_g -> failwith "connect: null graph node"
  | Head_g l, _, _ 
  | Node_g l, _, _ ->
    insert l 0 n2

let disconnect n1 n2 =
  match n1 with
  | Null_g -> failwith "disconnect: null graph node"
  | Head_g l, _, _
  | Node_g l, _, _ ->
    if (*is_in n2 l*) then
      (*take n2 out of l*)
    else
      g

let size g =
  (*
  size_unwrapped g ret 
    match g.list with
    | Null -> ret 
    | Head
    | Node -> size_unwrapped g (i+1) 
  *)

let traverse_to g i =
  (*
    if g.v = i then g 
    else
      List.iter (getnode i) root.list
  *)

let select g n
  (*
  if n is in g then
    g.selected := n 
  else failwith 
  *)

let is_selected_linear g
  (*
    if g.selected = Null then
      failwith "is_selected_linear: arg is null"
    else
      get size while traversing linearly with current selected
      search whole graph with DFS, counting size of selected along the way
      if sizes don't match then false else true
  *)