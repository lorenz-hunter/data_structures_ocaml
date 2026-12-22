open Your_list 

type 'a set = {elems: 'a list ref}

let new_set elem = {elems=(new_stub elem)}

let new_full l = {elems=l}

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
        match prev |> getv with
        | V prev_v ->
          if prev_v <= this_node_v then
            is_ordered_unwrapped ~cur:next ~prev:cur
          else false
        | L _ -> failwith "is_ordered: argument is 2d"
      with _ -> failwith "is_ordered: argument set is not int set" end;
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
    | Node (next, this_node_v) ->
      let v = V this_node_v in
        if exists v store then
          iter ~store next (insert acc v 0)
        else
          iter ~store:(insert store v 0) next acc  
    | Head_2 (next, this_node_l)
    | Node_2 (next, this_node_l) ->
      let l = L this_node_l in
        if exists l store then
          iter ~store next (insert acc l 0)
        else
          iter ~store:(insert store l 0) next acc  
  in iter (extend s1.elems s2.elems) (null_node ())

(*Find the elements which are only in set 1.*)
let difference (s1: 'a set) (s2: 'a set) =
  let rec iter = fun (e1: 'a list ref) (acc: 'a list ref) ->
    match e1 |> (!) with
    | Null -> {elems=reverse acc}
    | Head (next, this_node_v)
    | Node (next, this_node_v) ->
      if member (V this_node_v) s2 then
        iter next acc
      else
        iter next (insert acc (V this_node_v) 0)
    | Head_2 (next, this_node_l)
    | Node_2 (next, this_node_l) ->
      if member (L this_node_l) s2 then
        iter next acc
      else
        iter next (insert acc (L this_node_l) 0)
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
    | Node (next, this_node_v) ->
      if member (V this_node_v) s2 then
        iter next 
      else
        false
    | Head_2 (next, this_node_l)
    | Node_2 (next, this_node_l) ->
      if member (L this_node_l) s2 then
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
    | Node (next, this_node_v) ->
      if not_member (V this_node_v) s2 then
        iter next 
      else
        false
    | Head_2 (next, this_node_l)
    | Node_2 (next, this_node_l) ->
      if not_member (L this_node_l) s2 then
        iter next 
      else
        false
  in iter s1.elems

(*An ordered integer set must be the argument.*)
let rbs (arg: int) (s: int set) =
  let rec iter = fun (the_set: int set) (arg: int) ->
    try
      begin let partitioned: 'a list ref = partition the_set.elems ( (size the_set.elems) / 2 ) in
        match search partitioned 1, search partitioned 0 with
          | L rhs, L lhs ->
            let middle: int = search rhs 0 |> any_v in
              begin match (arg < middle), (arg > middle) with
              | true, false -> iter {elems=lhs} arg 
              | false, true -> iter {elems=rhs} arg 
              | false, false -> if size rhs = 0 then false else true
              | _, _ -> failwith "rbs: match" end 
          | L _, V _ | V _, L _ | V _, V _ -> failwith "rbs: invalid argument" end
      with exn -> if Printexc.to_string exn = "Failure(\"partition: invalid argument\")" then false else raise exn
  in iter s arg

let rbs_t (i_arg: int) (s: ('a * int) set) =
  if s = {elems=null_node ()} then failwith "rbs_t: empty set"
  else
    let rec iter = fun (cur: ('a * int) set) (target_i: int) ->
      let cur_i = (size cur.elems) / 2 in
      let partitioned = partition cur.elems cur_i in
      match search partitioned 0, search partitioned 1 with
      | L lhs, L rhs ->
        let middle: 'a * int  = search rhs 0 |> any_v in
          begin match (i_arg > snd middle), (i_arg < snd middle) with (*`snd middle` = index of `middle`.*)
          | true, false -> iter {elems=rhs} (snd middle) 
          | false, true -> iter {elems=lhs} (snd middle) (*Next iteration, we will split the list at the new middle index we have just found*) 
          | false, false ->
            fst middle (*return*) 
          | _, _ -> failwith "rbs_t: match" end
      | L _, V _ | V _, L _ | V _, V _ -> failwith "rbs_t: match" 
    in iter s i_arg 