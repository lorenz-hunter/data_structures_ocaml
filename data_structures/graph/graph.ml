open List

type 'a selected = (*just like 'a list*)
  | Null_s
  | Head_s of 'a selected ref * ('a * int)
  | Node_s of 'a selected ref * ('a * int)

type 'a graph =
  | Null_g
  | Head_g of 'a graph list * ('a * int) * 'a selected 
  | Node_g of 'a graph list * ('a * int) * 'a selected 

let getlist g =
  match g with
  | Null_g -> failwith "getnode: null node"
  | Head_g l, _, _
  | Node_g l, _, _ -> l 
  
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

let disconnect n1 (n2: 'a graph) =
  match n1 with
  | Null_g -> failwith "disconnect: null graph node"
  | Head_g l, pair, s ->
    if exists n2 l then
      Head_g (remove l n2) pair, s 
    else
      g
  | Node_g l, pair, s ->
    if exists n2 l then
      Node_g (remove l n2) pair, s 
    else
      g

let size g =
  let rec size_unwrapped = fun g (memos=Null) ->
    match g with
    | Null_g -> 0 
    | Head_g graph_list, _, _
    | Node_g graph_list, _, _ ->
      if exists g memos then 0
      else
        match graph_list |> (!) with
        | Head (next_g, cur)
        | Node (next_g, cur) ->
          size_unwrapped next_g (append memos g) + 1 
        | Head_2 (_, _)
        | Node_2 (_, _) -> failwith "size: does not take 2d lists"
        | Null -> 0 
  in size_unwrapped g 0

let traverse_to g i =
  let rec t_unwrapped = fun g ->
    match g with
    | Null_g -> failwith "traverse_to: target node should not be null"
    | Head_g graph_list, pair, _
    | Node_g graph_list, pair, _ ->
      if pair |> snd = i then g
      else
        match graph_list |> (!) with
        | Head (next_g, _)
        | Node (next_g, _) ->
          t_unwrapped next_g;
        | Head_2 (_, _)
        | Node_2 (_, _) -> failwith "traverse_to: does not take 2d lists"
        | Null -> failwith "traverse_to: target node should be in graph"

let select g
  match g with
  | Null_g -> failwith "select: null node"
  | Head_g _, _, selected ->
    selected := Head_s (Null_s, getpair g)
  | Node_g _, _, selected ->
    selected := Node_s (Null_s, getpair g)

let is_selected_linear g
  let sel = g |> getsel in
    if sel = Null_s then
      failwith "is_selected_linear: arg is null"
    else
      let lin_s = List.size sel and rec graph_s = fun g (memos=Null) (sel_s=0) -> 
        (*like Graph.size, but count sel's along the way.*)
        match g with
        | Null_g -> 0 
        | Head_g graph_list, _, _
        | Node_g graph_list, _, _ ->
          if exists g memos then 0
          else
            match graph_list |> (!) with
            | Head (next_g, _)
            | Node (next_g, _) ->
              if g |> getsel != Null_s then 
                size_unwrapped next_g (append memos g) + 1 
              else
                size_unwrapped next_g (append memos g)
            | Head_2 (_, _)
            | Node_2 (_, _) -> failwith "is_selected_linear: graph list was 2d"
            | Null -> 0 
      in lin_s = graph_s g
