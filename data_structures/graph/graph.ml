open List
open Stack

type 'a selected =
  | Null_s
  | Head_s of 'a selected ref * 'a
  | Node_s of 'a selected ref * 'a

type 'a graph =
  | Null_g
  | Head_g of ('a graph ref) list ref * ('a * int) * 'a selected ref
  | Node_g of ('a graph ref) list ref * ('a * int) * 'a selected ref 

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

(*The first argument must be the origin; the second must be the target.
 The return value is the same as origin in all cases.*)
let connect (origin: 'a graph ref) (target: 'a graph ref) =
  match !origin with
  | Null_g -> failwith "connect: null graph node"
  | Head_g (l, pair, sel) ->
    Head_g (insert l (V target) 0, pair, sel)
  | Node_g (l, pair, sel) ->
    Node_g (insert l (V target) 0, pair, sel)

let disconnect (origin: 'a graph ref) (target: 'a graph ref) =
  match !origin with
  | Null_g -> failwith "disconnect: null graph node"
  | Head_g (l, pair, s) ->
    if exists (V target) l then
      let i = index l (V target) in
      Head_g (remove l i, pair, s)
    else
      !origin
  | Node_g (l, pair, s) ->
    if exists (V target) l then
      let i = index l (V target) in
        Node_g (remove l i, pair, s)
    else
      !origin

let rec size = fun ?(memos=null_node ()) g ->
  let rec iter = fun gl ->
    match gl |> (!) with
    | Head (next, cur_g)
    | Node (next, cur_g) ->
      iter next + size ~memos:(append (V g) memos) cur_g
    | Head_2 (_, _)
    | Node_2 (_, _) -> failwith "size: does not take 2d lists"
    | Null -> 0 
  in match !g with
    | Null_g -> 0
    | Head_g (graph_list, _, _) ->
      iter graph_list + 1
    | Node_g (graph_list, _, _) ->
      if exists (V g) memos then 0 
      else iter graph_list + 1

let rec traverse_to ?(memos=null_node ()) g i =
  let rec iter = fun gl ret ->
    match gl |> (!) with
    | Head (next, cur_g)
    | Node (next, cur_g) ->
      if ret != Null_g then ret
      else iter next (traverse_to ~memos:(append (V g) memos) cur_g i) 
    | Head_2 (_, _)
    | Node_2 (_, _) -> failwith "traverse_to: does not take 2d lists"
    | Null -> failwith "traverse_to: target node not in graph" 
  in match !g with
    | Null_g -> failwith "traverse_to: target node should not be null"
    | Head_g (graph_list, pair, _)
    | Node_g (graph_list, pair, _) ->
      if pair |> snd = i then !g
      else iter graph_list Null_g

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
              let next_g = next |> getv |> any_v in
                if g |> getsel != ref Null_s then 
                  graph_s ~memos:(append (V g) memos) next_g + 1 
                else
                  graph_s ~memos:(append (V g) memos) next_g
            | Head_2 (_, _)
            | Node_2 (_, _) -> failwith "is_selected_linear: graph list was 2d"
            | Null -> 0 
      in 1 (*List.size sel*) = graph_s g (*size of selected = total # of selected nodes*)
