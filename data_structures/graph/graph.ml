open Your_list
open Stack

type 'a graph =
  | Null_g
  | Head_g of ('a graph ref) sll ref * ('a * int) * ('a graph ref * int)
  | Node_g of ('a graph ref) sll ref * ('a * int) * ('a graph ref * int) 

let none_selected = fun () -> (Null_g |> ref, -1)

let new_graph (p: 'a * int) = Head_g (ref Null, p, none_selected ()) |> ref

let new_node (p: 'a * int) = Node_g (ref Null, p, none_selected ()) |> ref

let getsll g =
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

let connect (origin: 'a graph ref) (target: 'a graph ref) =
  match !origin, !target with
  | Null_g, Null_g -> failwith "connect: null graph node"
  | Head_g (ol, op, os), Node_g (tl, tp, ts) -> begin
    target := Node_g (insert tl (V origin) 0, tp, ts); (*Hey. Whenever you insert, it produces a cycle.*)
    origin := Head_g (insert ol (V target) 0, op, os); end
  | Node_g (ol, op, os), Head_g (tl, tp, ts) -> begin
    target := Head_g (insert tl (V origin) 0, tp, ts);
    origin := Node_g (insert ol (V target) 0, op, os); end
  | Node_g (ol, op, os), Node_g (tl, tp, ts) -> begin
    target := Node_g (insert tl (V origin) 0, tp, ts);
    origin := Node_g (insert ol (V target) 0, op, os); end
  | _, _ -> failwith "connect: incompatible types"

let rec is_in (arg: 'a graph ref) (l: ('a graph ref) sll ref) =
  match l |> (!) with
  | Head (next, cur)
  | Node (next, cur) ->
    if (arg |> getpair) = (cur |> getpair) then true
    else is_in arg next;
  | Null -> false
  | _ -> failwith "is_in: does not accept 2d lists"

let rec index_g ?(acc=0) (l: ('a graph ref) sll ref) (arg: 'a graph ref) =
  match l |> (!) with
  | Head (next, cur)
  | Node (next, cur) ->
    if (arg |> getpair) = (cur |> getpair) then acc
    else index_g ~acc:(acc+1) next arg;
  | Null -> failwith "index_g: arg not in list"
  | _ -> failwith "index_g: does not accept 2d lists"

let disconnect (origin: 'a graph ref) (target: 'a graph ref) =
  match !origin, !target with
  | Null_g, Null_g -> failwith "disconnect: null graph node"
  | Head_g (ol, op, os), Node_g (tl, tp, ts) ->
    let oi = index_g ol target and ti = index_g tl origin in
      if is_in origin tl && is_in target ol then begin (*if edge exists...*)
        origin := Head_g (remove ol oi, op, os);
        target := Node_g (remove tl ti, tp, ts); end
      else
        failwith "disconnect: edge not in graph"
  | Node_g (ol, op, os), Head_g (tl, tp, ts) ->
    let oi = index_g ol target and ti = index_g tl origin in
      if is_in origin tl && is_in target ol then begin (*if edge exists...*)
        origin := Node_g (remove ol oi, op, os);
        target := Head_g (remove tl ti, tp, ts); end
      else
        failwith "disconnect: edge not in graph"
  | Node_g (ol, op, os), Node_g (tl, tp, ts) ->
    let oi = index_g ol target and ti = index_g tl origin in
      if is_in origin tl && is_in target ol then begin (*if edge exists...*)
        origin := Node_g (remove ol oi, op, os);
        target := Node_g (remove tl ti, tp, ts); end
      else
        failwith "disconnect: edge not in graph"     
  | _, _ -> failwith "disconnect: incompatible types"

let rec size = fun ?(memos=ref Null) g ->
  let rec iter = fun gl ->
    match gl |> (!) with
    | Head (next, cur_g)
    | Node (next, cur_g) ->
      if is_in cur_g memos then 0 (*do not iterate*)
      else iter next + size ~memos:(append (V g) memos) cur_g
    | Head_2 (_, _)
    | Node_2 (_, _) -> failwith "size: does not take 2d slls"
    | Null -> 0
  in match !g with
    | Null_g -> 0
    | Head_g (graph_sll, _, _) ->
      iter graph_sll
    | Node_g (graph_sll, _, _) ->
      if is_in g memos then 0 (*if g is in memos...*)
      else iter graph_sll + 1

let rec traverse_to ?(memos=ref Null) g i =
  let rec iter = fun gl ret ->
    match gl |> (!) with
    | Head (next, cur_g)
    | Node (next, cur_g) ->
      traverse_to ~memos:(append (V g) memos) cur_g i |> iter next
    | Head_2 (_, _)
    | Node_2 (_, _) -> failwith "traverse_to: does not take 2d slls"
    | Null -> if ret = Null_g then failwith "traverse_to: node not in graph" else ret
  in match !g with
    | Null_g -> failwith "traverse_to: target node should not be null"
    | Head_g (graph_sll, pair, _)
    | Node_g (graph_sll, pair, _) ->
      if pair |> snd = i then !g
      else iter graph_sll Null_g

(*
(*Check if a node exists in the graph. Returns bool.*)
let rec exists_g ?memos:(ref Null) (arg: 'a graph ref) (cur_head: 'a graph ref) = 
  match cur_head |> (!) with
  | Head_g (graph_sll, pair, _) ->
    if exists pair memos then (*don't traverse*)  
    else (**)
      let rec iter = fun l ->
        match l |> (!) with
        | Head (next, cur)
        | Node (next, cur) -> (*each `cur` is 'a graph ref*)
          if exists cur.pair memos then iter next (*if it is in memos, don't traverse to it.*)
            (*if you can't traverse to anything, it is not in the graph (false)*)
          else if cur.pair = arg.pair then true (*if you can traverse so something & something=arg, true*)
          else exists_g ?memos:(append cur_head memos) arg cur (*if you can traverse to something & something !=arg, iterate*)
        | Null -> false
        | _ -> failwith "exists_g: the graph_sll is two-dimensional";
      iter graph_sll; (*return*)
  | Null_g -> failwith "exists_g: Head should not be null" 
  | _ -> failwith "exists_g: One of the arguments is a node instead of a graph"
*)