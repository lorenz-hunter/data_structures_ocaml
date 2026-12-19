open List
open Stack

type 'a graph =
  | Null_g
  | Head_g of ('a graph ref) list ref * ('a * int) * ('a graph ref * int)
  | Node_g of ('a graph ref) list ref * ('a * int) * ('a graph ref * int) 

let none_selected = fun () -> (Null_g |> ref, -1)

let new_graph (p: 'a * int) = Head_g (null_node (), p, none_selected ()) |> ref

let new_node (p: 'a * int) = Node_g (null_node (), p, none_selected ()) |> ref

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
  | Head_g (_, _, stack)
  | Node_g (_, _, stack) -> stack

(*The first argument must be the origin; the second must be the target.
The return value is the same as origin in all cases.*)
let connect (origin: 'a graph ref) (target: 'a graph ref) =
  match !origin, !target with
  | Null_g, Null_g -> failwith "connect: null graph node"
  | Head_g (ol, op, os), Node_g (tl, tp, ts) -> begin
    target := Node_g (insert tl (V origin) 0, tp, ts);
    origin := Head_g (insert ol (V target) 0, op, os); end
  | Node_g (ol, op, os), Head_g (tl, tp, ts) -> begin
    target := Head_g (insert tl (V origin) 0, tp, ts);
    origin := Node_g (insert ol (V target) 0, op, os); end
  | Node_g (ol, op, os), Node_g (tl, tp, ts) -> begin
    target := Node_g (insert tl (V origin) 0, tp, ts);
    origin := Node_g (insert ol (V target) 0, op, os); end
  | _, _ -> failwith "connect: incompatible types"


let disconnect (origin: 'a graph ref) (target: 'a graph ref) =
  match !origin, !target with
  | Null_g, Null_g -> failwith "disconnect: null graph node"
  | Head_g (ol, op, os), Node_g (tl, tp, ts) ->
    if exists (V target) ol && exists (V origin) tl then
      let oi = index ol (V target) and ti = index tl (V origin) in begin
        origin := Head_g (remove ol oi, op, os);
        target := Node_g (remove tl ti, tp, ts); end
    else
      failwith "disconnect: no edge between args"
  | Node_g (ol, op, os), Head_g (tl, tp, ts) ->
    if exists (V target) ol && exists (V origin) tl then
      let oi = index ol (V target) and ti = index tl (V origin) in begin
        origin := Node_g (remove ol oi, op, os);
        target := Head_g (remove tl ti, tp, ts); end
    else
      failwith "disconnect: no edge between args"
  | Node_g (ol, op, os), Node_g (tl, tp, ts) ->
    if exists (V target) ol && exists (V origin) tl then
      let oi = index ol (V target) and ti = index tl (V origin) in begin
        origin := Node_g (remove ol oi, op, os);
        target := Node_g (remove tl ti, tp, ts); end
    else
      failwith "disconnect: no edge between args"
  | _, _ -> failwith "disconnect: incompatible types"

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
(*
(*When you select two nodes, you create a `red edge` between them.*)
let select origin target =
  match origin |> (!) with
  | Null_g -> failwith "select: origin is null"
  | Head_g (adj, o_pair, s)
  | Node_g (adj, o_pair, s) ->
    if not (exists (V target) adj) then
      failwith "select: target not in adj"
    else
      s := Node_s (target, o_pair)
*)