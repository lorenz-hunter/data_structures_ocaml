open List 

type 'a set = {elems: 'a list ref}

let new_set elem = {elems=(new_stub elem)}

let rec to_list set =
  let rec unpack (list_head: 'a list ref) ret =
    match list_head |> (!) with
    | Null -> ret
    | Head (cur_next, cur_v)
    | Node (cur_next, cur_v) ->
      unpack cur_next (ret @ [cur_v]);
    | Head_2 (_, _) | Node_2 (_, _) -> failwith "to_list: argument is 2d"
  in unpack set.elems []

let member (elem: 'a any) (set: 'a set) =
  exists elem set.elems

let not_member (elem: 'a any) (set: 'a set) =
  not (exists elem set.elems)

let cardinality set =
  size set.elems

(*This only works for integer sets.*)
let rec is_ordered = fun set ->
  let rec is_ordered_unwrapped = fun ~(cur: 'a list ref) ~(prev: 'a list ref) ->
    match cur |> (!) with
    | Null -> true
    | Head (next, this_node_v)
    | Node (next, this_node_v) -> begin
      try
        if prev |> getv <= this_node_v then
          is_ordered_unwrapped ~cur:next ~prev:cur
        else false
      with _ -> failwith "is_ordered: invalid argument" end;
    | Head_2 (_, _) | Node_2 (_, _) -> failwith "is_ordered: argument is 2d"
  in
    if size set.elems > 2 then
      is_ordered_unwrapped ~cur:(set.elems |> getnext) ~prev:set.elems
    else if size set.elems == 2 then
      let cur = set.elems |> getnext
      and prev = set.elems in
        if getv prev <= getv cur then true
        else false
    else true

(*Order is preserved. If s1 and s2 are ordered sets, union s1 s2 will be an ordered set.*)
let union s1 s2 =
  let rec iter = fun (cur: 'a list ref) (acc: 'a list ref) ->
    match cur |> (!) with
    | Null ->
      let ret = acc |> reverse in 
        {elems=ret}
    | Head (next, _)
    | Node (next, _)
    | Head_2 (next, _)
    | Node_2 (next, _) ->
      if exists (getv cur) acc then begin
        iter next acc end
      else begin
        iter next (insert acc (getv cur) 0) end
  in 
    if size s1.elems = 0 && size s2.elems = 0 then (*edge case*)
      {elems=null_node ()}
    else
      iter (extend s1.elems s2.elems) (null_node ())

(*Order is preserved. If s1 and s2 are ordered sets, intersection s1 s2 will be an ordered set.*)
let intersection (s1: 'a set) (s2: 'a set) =
  let rec iter = fun ?(store: 'a list ref = null_node ()) (l: 'a list ref) (acc: 'a list ref)  ->
    match l |> (!) with
    | Null -> {elems=reverse acc}
    | Head (next, this_node_v)
    | Node (next, this_node_v)
    | Head_2 (next, this_node_v)
    | Node_2 (next, this_node_v)
      if exists this_node_v store then
        iter ~store next (insert acc this_node_v 0)
      else
        iter ~store:(insert store this_node_v 0) next acc  
  in iter (extend s1.elems s2.elems) (null_node ())

(*Find the elements which are only in set 1.*)
let difference (s1: 'a set) (s2: 'a set) =
  let rec iter = fun (e1: 'a list ref) (acc: 'a list ref) ->
    match e1 |> (!) with
    | Null -> {elems=reverse acc}
    | Head (next, this_node_v)
    | Node (next, this_node_v)
    | Head_2 (next, this_node_v)
    | Node_2 (next, this_node_v) ->
      if member this_node_v s2 then
        iter next acc
      else
        iter next (insert acc this_node_v 0)
  in iter s1.elems (null_node ())

(*Order is preserved.*)
let sym_diff (s1: 'a set) (s2: 'a set) =
  (*Determine which elements are not in the intersection.*)
  let d1 = difference s1 s2 and d2 = difference s2 s1 in
    {elems=extend d1.elems d2.elems}

(*Check if s1 is a subset of s2.*)
let is_subset s1 s2 =
  let rec iter = fun (e1: 'a list ref) ->
    match e1 |> (!) with
    | Null -> true
    | Head (next, this_node_v)
    | Node (next, this_node_v)
    | Head_2 (next, this_node_v)
    | Node_2 (next, this_node_v) _>
      if member this_node_v s2 then
        iter next 
      else
        false
  in iter s1.elems

(*Check if s1 is a superset of s2.*)
let is_superset s1 s2 =
  is_subset s2 s1

let is_disjoint s1 s2 =
  let rec iter = fun (e1: 'a list ref) ->
    match e1 |> (!) with
    | Null -> true 
    | Head (next, this_node_v)
    | Node (next, this_node_v)
    | Head_2 (next, this_node_v)
    | Node_2 (next, this_node_v) ->
      if not_member this_node_v s2 then
        iter next 
      else
        false
  in iter s1.elems

(*An ordered integer set must be the argument.*)
let rbs (v: 'a any) (s: int set) =
  let rec iter = fun (the_set: int set) (v: int) ->
    try
      let partitioned = partition the_set.elems ( (size the_set.elems) / 2 ) and set_is_1d: bool = typ the_set.elems in
      let middle: 'a any = search (search partitioned 1) 0 and lhs: 'a list ref = search partitioned 0 and rhs: 'a list ref = search partitioned 1 in
        match (v < middle), (v > middle) with
        | true, false -> iter {elems=lhs} v
        | false, true -> iter {elems=rhs} v
        | false, false ->
          match v, middle with
          | V v, V middle_v ->
            if v = middle_v then true
          | L l, L middle_l ->
            if is_identical l middle_l then true
          | _, _ -> failwith "rbs: v and set not same dimension"
        | _ -> if not_member v the_set then false else true
    with exn -> if Printexc.to_string exn = "Failure(\"partition: invalid argument\")" then false else raise exn
  in iter s v

let rbs_t (i_arg: int) (s: ('a * int) set) =
  if s = {elems=null_node ()} then failwith "rbs_t: empty set"
  else
    let rec iter = fun (cur: ('a * int) set) (target_i: int) ->
      let cur_i = (size cur.elems) / 2 in
      let partitioned = partition cur.elems cur_i in
      let middle: 'a any * int = search (search_2 partitioned 1) 0 and lhs = search_2 partitioned 0 and rhs = search_2 partitioned 1 in
      let middle_v = fst middle and middle_i = snd middle in
        match (target_i < middle_i), (target_i > middle_i) with
        | true, false -> iter {elems=lhs} target_i 
        | false, true -> iter {elems=rhs} target_i 
        | false, false ->
          match v, middle_v with
          | V _, V _ -> if v = middle_v then V middle_v
          | L _, L _ -> if is_identical v middle_v then L middle_v
        | _, _ -> failwith "rbs_t: match" 
    in iter s i_arg 