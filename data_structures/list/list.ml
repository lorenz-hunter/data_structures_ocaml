type 'a stdlist = 'a list

type 'a list =
  | Null
  | Head of 'a list ref * 'a 
  | Node of 'a list ref * 'a
  | Head_2 of 'a list ref * 'a list ref
  | Node_2 of 'a list ref * 'a list ref

type 'a any = V of 'a | L of 'a list ref 

let getnext (arg: 'a any) =
  match arg with
  | V _ -> failwith "getnext: value cannot be unwrapped"
  | L node ->
    match !node with
    | Null -> failwith "getnext: null node"
    | Node (l, _)
    | Head (l, _)
    | Head_2 (l, _)
    | Node_2 (l, _) -> L l (*returns a ref*)

let getv (arg: 'a any) =
  match arg with
  | V _ -> failwith "getv: value cannot be unwrapped"
  | L node ->
    match !node with
    | Null -> failwith "getv: null node"
    | Node (_, v) 
    | Head (_, v)
    | Head_2 (_, v)
    | Node_2 (_, v) -> v 

let null_node () = ref Null

let new_stub (arg: 'a any) =
  match arg with
  | V v -> Head (null_node (), v) |> ref |> L (*return any*)
  | L l -> Head_2 (null_node (), l) |> ref |> L (*return any*)

let new_list next (arg: 'a any)
  match arg with
  | V v -> Head (next, v) |> ref |> L (*return any*)
  | L l -> Head_2 (next, l) |> ref |> L (*return any*)

let new_node next (arg: 'a any)
  match arg with
  | V v -> Node (next, v) |> ref |> L (*return any*)
  | L l -> = Node_2 (next, l) |> ref |> L (*return any*)

let append (v: 'a) (head: 'a list ref) =
  if head = null_node () then
    new_stub v (*return*)
  else
    let head_next = head |> getnext and head_v = head |> getv in
    let rec append_unwrapped = fun ~(v: 'a) ~(cur: 'a list ref) ->
      match cur |> (!) with
      | Head (next, _)
      | Node (next, _) -> append_unwrapped ~v ~cur:next
      | Null ->
        cur := Node (null_node (), v); (*traverse to end of list, then make last node the new one.*)
        new_list head_next head_v (*return*)
      | Head_2 (_, _) | Node_2 (_, _) -> failwith "append: argument is 2d"
    in append_unwrapped ~v ~cur:head_next

let size (head: 'a list ref) =
  let rec size_unwrapped = fun ~(cur: 'a list ref) ~(acc: int) ->
    match cur |> (!) with
    | Head (next, _)
    | Node (next, _) -> size_unwrapped ~cur:next ~acc:(acc+1) 
    | Null -> acc
    | Head_2 (_, _) | Node_2 (_, _) -> failwith "size: argument is 2d"
  in
    if head = null_node () then 0
    else size_unwrapped ~cur:(head |> getnext) ~acc:1

(*Return the value associated with the index*)
let search (head: 'a list ref) (index: int) = 
  if index < 0 then failwith "search: invalid index";
  let rec search_unwrapped = fun ~(cur: 'a list ref) ~(index: int) ->
    match cur |> (!) with
    | Head (next, v)
    | Node (next, v) ->
      if index = 1 then v
      else search_unwrapped ~cur:next ~index:(index-1)
    | Null -> failwith "search: out of bounds"
    | Head_2 (_, _) | Node_2 (_, _) -> failwith "search: argument is 2d"
  in 
    if index = 0 then head |> getv
    else search_unwrapped ~cur:(head |> getnext) ~index

(*Check if a value `v` exists in the list `ll`. Returns bool.*)
let exists (v: 'a) (head: 'a list ref) =
  let rec exists_unwrapped = fun (cur: 'a list ref) ->
    match cur |> (!) with
    | Head (next, cur_v)
    | Node (next, cur_v) ->
      if v = cur_v then true
      else
        exists_unwrapped next
    | Null -> false 
    | Head_2 (_, _) | Node_2 (_, _) -> failwith "exists: argument is 2d"
  in
    if head = ref Null then false
    else if v = (head |> getv) then true
    else exists_unwrapped (head |> getnext)

let insert (head: 'a list ref) (v: 'a) (index: int) = 
  if index < 0 then failwith "insert: invalid index";
  if head = null_node () then new_stub v (*return a list*)
  else if index = 0 then begin (*case: index=0*)
    let cycle_preventer = new_node (head |> getnext) (head |> getv) in (*new node with head value*)
      new_list cycle_preventer v end (*return*)
  else
    let head_next = head |> getnext and head_v = head |> getv in
    let rec insert_unwrapped = fun ~(cur: 'a list ref) ~(v: 'a) ~(index: int) ->
      match cur |> (!) with
      | Head (next, _)
      | Node (next, _) ->
        if index = 2 then begin
          next := Node (next |> getnext, v);
          new_list head_next head_v end (*return*) 
        else
          insert_unwrapped ~cur:next ~index:(index-1) ~v
      | Null -> failwith "insert: out of bounds";
      | Head_2 (_, _) | Node_2 (_, _) -> failwith "insert: argument is 2d"
    in insert_unwrapped ~cur:head_next ~v ~index

let remove (head: 'a list ref) (index: int) = 
  if index < 0 then failwith "remove: invalid index";
  if index >= size head then failwith "remove: invalid index";
  match index with
  | 0 ->
    let newnext = head |> getnext |> getnext and newv = head |> getnext |> getv in 
      new_list newnext newv (*return this*)
  | 1 ->
    let nextnext = head |> getnext |> getnext and head_v = head |> getv in
      new_list nextnext head_v (*return this*)
  | _ ->
    let rec remove_unwrapped = fun ~(cur: 'a list ref) ~(index: int) ->
      let next = cur |> getnext and nextnext = cur |> getnext |> getnext
      and head_next = head |> getnext and head_v = head |> getv in 
        match nextnext |> (!) with (*=nextnext*)
        | Head (_, _)
        | Node (_, _) ->
          if index = 1 then begin
            next := !nextnext;
            new_list head_next head_v (*return*)
          end else
            remove_unwrapped ~cur:next ~index:(index-1)
        | Null ->
          next := Null;
          new_list head_next head_v (*return*)
        | Head_2 (_, _) | Node_2 (_, _) -> failwith "remove: argument is 2d"
    in remove_unwrapped ~cur:head ~index

let extend (head_one: 'a list ref) (head_two: 'a list ref) = 
  if head_one = null_node () then head_two
  else
    let head_one_next = head_one |> getnext and head_two_next = head_two |> getnext
    and head_one_v = head_one |> getv and head_two_v = head_two |> getv in
      let rec extend_unwrapped = fun ~(cur: 'a list ref) ->
        match cur |> (!) with
        | Head (next, _)
        | Node (next, _) ->
          extend_unwrapped ~cur:next
        | Null ->
          cur := Node (head_two_next, head_two_v);
          new_list head_one_next head_one_v (*return this*)
        | Head_2 (_, _) | Node_2 (_, _) -> failwith "extend: remove is 2d"
      in extend_unwrapped ~cur:head_one_next

let reverse (head: 'a list ref) =
  let revd_list: 'a list ref = null_node () in (*=arbitrary, mean-nothing value.*) 
  let rec reverse_unwrapped = fun ~(cur: 'a list ref) ~(p: 'a list ref) -> begin
    let next = cur |> getnext and nextnext = cur |> getnext |> getnext
    and next_v = cur |> getnext |> getv and cur_v = cur |> getv in
    match nextnext |> (!) with
    | Head (_, _)
    | Node (_, _) -> begin
      reverse_unwrapped ~cur:next ~p;
      let revd_next = p |> getnext in begin (*reference the last elem of reversed list*)
        revd_next := Node (null_node (), cur_v);
        p := p |> getnext |> (!) end end (*keep a pointer on the last node of revd_list.*)
    | Null -> begin
      revd_list := Head (cur, next_v); (*As we traverse backwards, append the node we see to `revd_list`*)
      p := revd_list |> getnext |> (!) end (*keep a pointer on the last node of revd_list.*)
    | Head_2 (_, _) | Node_2 (_, _) -> failwith "reverse: argument is 2d"
  end in begin
    match size head with
    | 0 -> revd_list
    | 1 -> head
    | 2 ->
      let first = search head 1 and second = search head 0 and empty_list = null_node () in
        append first empty_list |> append second
    | _ ->
      let _ = reverse_unwrapped ~cur:head ~p:(new_stub (head |> getv)) in
        revd_list end (*return this*)

(*The second list in the partition has its first elem
on the index argument.*)
let partition (head: 'a list ref) (i_arg: int) =
  if size head <= i_arg then failwith "partition: invalid argument";
  let first: 'a list ref = null_node () and second: 'a list ref = null_node () in
  let rec partition_unwrapped = fun ~(cur: 'a list ref) ~(i: int) ->
    let next = cur |> getnext and cur_v = getv cur in
      match next |> (!) with
      | Null ->
        if i >= i_arg then (second := (append cur_v second) |> (!));
      | Head (_, _)
      | Node (_, _) -> begin
        if i >= i_arg then (second := (append cur_v second) |> (!));
        partition_unwrapped ~cur:next ~i:(i+1); (*on way to Null, only mutate second. on way back, only mutate first.*)
        if i < i_arg then (first := (insert first cur_v 0) |> (!));
      end
      | Head_2 (_, _) | Node_2 (_, _) -> failwith "partition: argument is 2d"
  in
    if head = null_node () then failwith "partition: head is null"
    else begin
      let _ = partition_unwrapped ~cur:head ~i:0 in (*mutate first, second*)
      Head_2 (Node_2 (null_node (), second) |> ref, first) |> ref end (*return this*)

(*search a 2d list.*)
let search_2 (head: 'a list ref) (index: int) = 
  if index < 0 then failwith "search_2: invalid index";
  let rec search_2_unwrapped = fun ~(cur: 'a list ref) ~(index: int) ->
    match cur |> (!) with
    | Head (_, _) | Node (_, _) -> failwith "search_2: argument is 1d"
    | Null -> failwith "search_2: out of bounds"
    | Head_2 (next, cur_v)
    | Node_2 (next, cur_v) ->
      if index = 1 then cur_v 
      else search_2_unwrapped ~cur:next ~index:(index-1)
  in
    if index = 0 then
      match head |> (!) with
      | Head_2 (_, head_v) -> head_v
      | _ -> failwith "search_2: invalid argument"
    else search_2_unwrapped ~cur:(head |> getnext_2) ~index
