open List

type 'a selected =
  | Null_s
  | Head_s of 'a selected ref * 'a
  | Node_s of 'a selected ref * 'a

type 'a graph =
  | Null_g
  | Head_g of ('a graph) list ref * ('a * int) * 'a selected ref
  | Node_g of ('a graph) list ref * ('a * int) * 'a selected ref 

let new_graph (p: 'a * int) = Head_g (null_node (), p, ref Null_s) |> ref

let new_node (p: 'a * int) = Node_g (null_node (), p, ref Null_s) |> ref

let getlist g =
  match !g with
  | Null_g -> failwith "getnode: null node"
  | Head_g (l, _, _)
  | Node_g (l, _, _) -> l 
  
let getpair g =
  match !g with
  | Null_g -> failwith "gettup: null node"
  | Head_g (_, pair, _)
  | Node_g (_, pair, _) -> pair 

let getsel g =
  match !g with
  | Null_g -> failwith "getsel: null node"
  | Head_g (_, _, cur)
  | Node_g (_, _, cur) -> cur 

let connect (n1: 'a graph ref) (n2: 'a graph ref) =
  match !n1 with
  | Null_g -> failwith "connect: null graph node"
  | Head_g (l, pair, sel) ->
    Head_g (insert l (V !n2) 0, pair, sel) 
  | Node_g (l, pair, sel) ->
    Node_g (insert l (V !n2) 0, pair, sel)

let disconnect (n1: 'a graph ref) (n2: 'a graph ref) =
  match !n1 with
  | Null_g -> failwith "disconnect: null graph node"
  | Head_g (l, pair, s) ->
    if exists (V !n2) l then
      let i = index l (V !n2) in
      Head_g (remove l i, pair, s)
    else
      !n1
  | Node_g (l, pair, s) ->
    if exists (V !n2) l then
      let i = index l (V !n2) in
      Node_g (remove l i, pair, s) 
    else
      !n1

let size g =
  let rec size_unwrapped = fun ?(memos=null_node ()) g ->
    match !g with
    | Null_g -> 0 
    | Head_g (graph_list, _, _)
    | Node_g (graph_list, _, _) ->
      if exists (V g) memos then 0
      else
        match graph_list |> (!) with
        | Head (next, _)
        | Node (next, _) ->
          let next_g = next |> getv |> any_v |> ref in
            size_unwrapped ~memos:(append (V g) memos) next_g + 1 
        | Head_2 (_, _)
        | Node_2 (_, _) -> failwith "size: does not take 2d lists"
        | Null -> 0 
  in size_unwrapped g

let traverse_to g i =
  let rec t_unwrapped = fun g ->
    match !g with
    | Null_g -> failwith "traverse_to: target node should not be null"
    | Head_g (graph_list, pair, _)
    | Node_g (graph_list, pair, _) ->
      if pair |> snd = i then !g
      else
        match graph_list |> (!) with
        | Head (next, _)
        | Node (next, _) ->
          let next_g = next |> getv |> any_v |> ref in
            t_unwrapped next_g;
        | Head_2 (_, _)
        | Node_2 (_, _) -> failwith "traverse_to: does not take 2d lists"
        | Null -> failwith "traverse_to: target node should be in graph"
  in t_unwrapped g

let select g =
  match !g with
  | Null_g -> failwith "select: null node"
  | Head_g (_, _, selected) ->
    selected := Head_s (ref Null_s, g |> getpair |> fst) (*this is wrong*)
  | Node_g (_, _, selected) ->
    selected := Node_s (ref Null_s, g |> getpair |> fst) (*this is wrong*)

let is_selected_linear g =
  let sel = g |> getsel in
    if sel = ref Null_s then
      failwith "is_selected_linear: arg is null"
    else
      let rec graph_s = fun ?(memos=null_node ()) g ->
        (*like Graph.size, but count sel's along the way.*)
        (*count the length of selected list*)
        (*Then count the number of 'selected' nodes via DFS*)
        (*If and only if these numbers are equal, then the selected nodes are linearly arranged.*)
        match !g with
        | Null_g -> 0 
        | Head_g (graph_list, _, _)
        | Node_g (graph_list, _, _) ->
          if exists (V g) memos then 0
          else
            match graph_list |> (!) with
            | Head (next, _)
            | Node (next, _) ->
              let next_g = next |> getv |> any_v |> ref in
                if g |> getsel != ref Null_s then 
                  graph_s ~memos:(append (V g) memos) next_g + 1 
                else
                  graph_s ~memos:(append (V g) memos) next_g
            | Head_2 (_, _)
            | Node_2 (_, _) -> failwith "is_selected_linear: graph list was 2d"
            | Null -> 0 
      in List.size sel = graph_s g (*size of selected = total # of selected nodes*)
