open Your_list
open Stack

type 'a graph =
  | Null_g
  | Head_g of ('a graph ref) sll ref * ('a * int) * ('a graph ref) sll ref
  | Node_g of ('a graph ref) sll ref * ('a * int) * ('a graph ref) sll ref

let none_selected = fun () -> ref Null 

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
  | Head_g (_, _, l)
  | Node_g (_, _, l) -> l 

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

(*Filter a graph sll.*)
let rec filter = fun ?(acc=null_node ()) ?(memos=null_node ()) (row: 'a graph ref sll ref) -> (*This could be shortened to Your_list.filter..*)
  match row |> (!) with
  | Head (_, cur)
  | Node (_, cur) ->
    if not (exists (V cur) memos) then
      filter ~acc:(append (V cur) acc) ~memos (remove row 0)
    else
      filter ~acc ~memos (remove row 0)
  | Null -> acc
  | Head_2 (_, _) | Node_2 (_, _) -> failwith "filter: does not accept 2d lists."

(*BFS Search for node.
Goes from `g` to `p`, where `p` and `g` both represent nodes. Returns a node*)
let rec traverse_to ?(memos=ref Null) ?(row=ref Null) g p =
  let cur_row = g |> getsll in
  match cur_row |> (!) with
  | Head (next, cur) -> begin
    (*GO RIGHT - Append to row so that we have a next case.*)
    if cur |> getpair = p then !cur
    else begin
      let next_g = Node_g (next, getpair g, getsel g) |> ref in
      let down = traverse_to ~memos:(append (V cur) memos) ~row:(extend row (cur |> getsll)) next_g p |> ref in
      match down |> (!) with
      | Head_g (_, _, new_memos) ->
        (*GO DOWN - Delete all members of row which are in memos to access next case.*)
        traverse_to ~memos:new_memos ~row:(null_node ()) down p
      | Node_g (_, _, _) -> !down (*return the result of searching g |> getsll*)
      | Null_g -> failwith "traverse_to: got Null_g in match." end end
  | Node (next, cur) ->
    (*GO RIGHT - append to memos to avoid cycles.*)
    if cur |> getpair = p then !cur
    else begin
      let next_g = Node_g (next, getpair g, getsel g) |> ref in
      traverse_to ~memos:(append (V cur) memos) ~row:(extend row (cur |> getsll)) next_g p;
    end
  | Null -> begin
    (*GO LEFT - Postorder code begins to dominate.*)
    (*
    if row = ref Null then failwith "traverse_to: row is null when it shouldn't be";
    Head_g (filter ~memos:memos row, getpair g, memos)*)
    Null_g end
  | Head_2 (_, _) | Node_2 (_, _) -> failwith "traverse_to: does not accept 2d lists"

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