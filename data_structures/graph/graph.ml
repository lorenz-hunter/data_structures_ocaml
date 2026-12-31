open Your_list
open Stack

(*First tuple is adjacencies or `graph_list` or `list` or `l`.*)
(*Last tuple is `selected` or `sel` or `s`. It is the shortest path from
the given node to the `Head_g`. It is used for various other things throughout.
It includes the `self` node as the last index and the `Head_g` node as the first index.*)
type 'a graph =
  | Null_g
  | Head_g of ('a graph ref) sll ref * ('a * int) * ('a graph ref) sll ref
  | Node_g of ('a graph ref) sll ref * ('a * int) * ('a graph ref) sll ref

let none_selected = fun () -> ref Null 

let new_graph (p: 'a * int) = Head_g (ref Null, p, none_selected ()) |> ref

let new_node (p: 'a * int) = Node_g (ref Null, p, none_selected ()) |> ref

let getsll g =
  match !g with
  | Null_g -> failwith "getsll: null node"
  | Head_g (l, _, _)
  | Node_g (l, _, _) -> l
  
let getpair g =
  match !g with
  | Null_g -> failwith "getpair: null node"
  | Head_g (_, pair, _)
  | Node_g (_, pair, _) -> pair

let getsel g =
  match !g with
  | Null_g -> failwith "getsel: null node"
  | Head_g (_, _, path)
  | Node_g (_, _, path) -> path 

let is_head g =
  match !g with
  | Null_g -> false 
  | Head_g (_, _, _) -> true
  | Node_g (_, _, _) -> false
  
let is_node g =
  match !g with
  | Null_g -> false 
  | Head_g (_, _, _) -> false 
  | Node_g (_, _, _) -> true 

let connect (origin: 'a graph ref) (target: 'a graph ref) =
  match !origin, !target with
  | Null_g, Null_g -> failwith "connect: two null node arguments"
  | Head_g (ol, op, os), Node_g (tl, tp, ts) -> begin
    (*Both origin and target have a `selected` which includes a `Head_g`.*)
    target := Node_g (insert tl (V origin) 0, tp, null_node () |> append (V origin) |> append (V target));
    origin := Head_g (insert ol (V target) 0, op, null_node ()) end
  | Node_g (ol, op, os), Head_g (tl, tp, ts) -> begin
    target := Head_g (insert tl (V origin) 0, tp, null_node ());
    origin := Node_g (insert ol (V target) 0, op, null_node () |> append (V target) |> append (V origin)) end
  | Node_g (ol, op, os), Node_g (tl, tp, ts) -> begin
    (*Only connect if there exists a head node in the graph*)
    (*Make sure that exactly one `Head_g` is in graph after changes.*)
    let rec head_in_graph = fun sel -> begin
      match sel |> (!) with
      | Head (next, cur)
      | Node (next, cur) -> begin
        match cur |> (!) with
        | Head_g (_, _, _) -> (true, cur)
        | Node_g (_, _, _) -> head_in_graph next
        | Null_g -> failwith "connect: there is Null_g in the graph" end
      | Null -> (false, ref Null_g)
      | _ -> failwith "connect: adjacency list is 2d" end
    in begin match head_in_graph os, head_in_graph ts with
    | (true, _), (false, _) -> begin
      target := Node_g (insert tl (V origin) 0, tp, os |> append (V target)); (*The first node of `sel` is always the `Head` with `Head_g`.*)
      origin := Node_g (insert ol (V target) 0, op, os) end
    | (false, _), (true, _) -> begin
      target := Node_g (insert tl (V origin) 0, tp, ts);
      origin := Node_g (insert ol (V target) 0, op, ts |> append (V origin)) end
    | (false, _), (false, _) ->
      failwith "connect: head not in graph"
    | (true, cur_o), (true, cur_t) -> (*i.e. creating a cycle or linking two trees together. Remove excess heads.*)
      if (cur_o |> getpair) = (cur_t |> getpair) then begin
        (*creating a cycle.*)
        target := Node_g (tl, tp, os |> append (V target));
        origin := Node_g (insert ol (V target) 0, op, os) end
      else begin
        (*linking two trees. Get rid of one head. (we choose target)*)
        target := Node_g (insert tl (V origin) 0, tp, os |> append (V target));
        origin := Node_g (insert ol (V target) 0, op, os) end
      end
    end
  | Null_g, _ | _, Null_g -> failwith "connect: attempt to connect to null"
  | _, _ -> failwith "connect: incompatible types"

let rec is_in (arg: 'a graph ref) (l: ('a graph ref) sll ref) =
  match l |> (!) with
  | Head (next, cur)
  | Node (next, cur) ->
    if (arg |> getpair) = (cur |> getpair) then true
    else is_in arg next
  | Null -> false
  | _ -> failwith "is_in: does not accept 2d lists"

let rec index_g ?(acc=0) (l: ('a graph ref) sll ref) (arg: 'a graph ref) =
  match l |> (!) with
  | Head (next, cur)
  | Node (next, cur) ->
    if (arg |> getpair) = (cur |> getpair) then acc
    else index_g ~acc:(acc+1) next arg
  | Null -> failwith "index_g: arg not in list"
  | _ -> failwith "index_g: does not accept 2d lists"

let disconnect (origin: 'a graph ref) (target: 'a graph ref) =
  match !origin, !target with
  | Null_g, Null_g -> failwith "disconnect: null graph node"
  | Head_g (ol, op, os), Node_g (tl, tp, ts) ->
    let oi = index_g ol target and ti = index_g tl origin in
      if is_in origin tl && is_in target ol then begin (*if edge exists...*)
        origin := Head_g (remove ol oi, op, os);
        target := Node_g (remove tl ti, tp, ts) end
      else
        failwith "disconnect: edge not in graph"
  | Node_g (ol, op, os), Head_g (tl, tp, ts) ->
    let oi = index_g ol target and ti = index_g tl origin in
      if is_in origin tl && is_in target ol then begin (*if edge exists...*)
        origin := Node_g (remove ol oi, op, os);
        target := Head_g (remove tl ti, tp, ts) end
      else
        failwith "disconnect: edge not in graph"
  | Node_g (ol, op, os), Node_g (tl, tp, ts) ->
    let oi = index_g ol target and ti = index_g tl origin in
      if is_in origin tl && is_in target ol then begin (*if edge exists...*)
        origin := Node_g (remove ol oi, op, os);
        target := Node_g (remove tl ti, tp, ts) end
      else
        failwith "disconnect: edge not in graph"     
  | _, _ -> failwith "disconnect: incompatible types"

(*DFS Search.*)
let rec size = fun ?(memos=ref Null) g ->
  let rec iter = fun gl ->
    match gl |> (!) with
    | Head (next, cur_g)
    | Node (next, cur_g) ->
      if is_in cur_g memos then 0 (*do not iterate*)
      else iter next + size ~memos:(insert memos (V g) 0) cur_g
    | Head_2 (_, _)
    | Node_2 (_, _) -> failwith "size: does not take 2d slls"
    | Null -> 0
  in match !g with
    | Null_g -> 0
    | Head_g (graph_sll, _, _)
    | Node_g (graph_sll, _, _) ->
      if is_in g memos then 0 (*if g is in memos...*)
      else iter graph_sll + 1

(*Filter a graph sll. Remove anything in `row` which is inside `memos`.*)
let rec filter = fun ?(acc=null_node ()) ?(memos=null_node ()) (row: 'a graph ref sll ref) -> (*This could be shortened to Your_list.filter..*)
  match row |> (!) with
  | Head (next, cur)
  | Node (next, cur) ->
    (*It's this which produces inf loop*)
    if not (is_in cur memos) then
      filter ~acc:(insert acc (V cur) 0) ~memos next 
    else
      filter ~acc ~memos next
  | Null -> acc
  | Head_2 (_, _) | Node_2 (_, _) -> failwith "filter: does not accept 2d lists."

(*BFS Exhaustive search.
Goes from `g` to `p`, where `p` and `g` both represent nodes.
Return Null_g if node not found in graph*)
let rec traverse_to ?(memos=ref Null) ?(row=ref Null) g p =
  (*include base case in memos*)
  let cur_row = g |> getsll and the_memos = (if memos=ref Null then append (V g) memos else memos) in
  match cur_row |> (!) with
  | Head (next, cur) -> begin
    (*GO RIGHT - Append to row so that we have a next case.*)
    if cur |> getpair = p then !cur
    else begin
      let below = filter ~memos:(insert the_memos (V cur) 0) (cur |> getsll) in
      let down = p |> traverse_to ~memos:(insert the_memos (V cur) 0) ~row:(extend row below) (Node_g (next, getpair g, getsel g) |> ref) in
      match down with
      | Head_g (new_row, pair, new_memos) -> begin
        (*GO DOWN - Delete all members of row which are in memos to access next case.*)
        traverse_to ~memos:new_memos ~row:(null_node ()) (ref down) p end
      | Node_g (_, _, _) -> down
      | _ -> failwith "traverse_to: returned Null_g"
    end
  end
  | Node (next, cur) ->
    (*GO RIGHT - append to memos to avoid cycles.*)
    if cur |> getpair = p then !cur
    else begin
      let below = filter ~memos:(insert the_memos (V cur) 0) (cur |> getsll) in
      p |> traverse_to ~memos:(insert the_memos (V cur) 0) ~row:(extend row below) (Node_g (next, getpair g, getsel g) |> ref)
    end
  | Null ->
    if row = null_node () then Null_g (*if node not found in graph, return Null_g.*)
    else Head_g (row, getpair g, the_memos) (*GO LEFT - Postorder code begins to dominate.*)
  | Head_2 (_, _) | Node_2 (_, _) -> failwith "traverse_to: does not accept 2d lists"
