type 'a stdlist = 'a list

type 'a list =
  | Null
  | Head of 'a list ref * 'a 
  | Node of 'a list ref * 'a

let getnext (node: 'a list ref) =
  match !node with
  | Null -> failwith "getnext: invalid argument"
  | Node (l, _)
  | Head (l, _) -> l (*returns a ref.*)

let getv (node: 'a list ref) =
  match !node with
  | Null -> failwith "getv: invalid argument"
  | Node (_, v) 
  | Head (_, v) -> v

let new_list v = Head (ref Null, v) |> ref

let new_node (next: 'a list ref) (v: 'a) = Node (next, v) |> ref

let append (v: 'a) (head: 'a list ref) =
  if head = ref Null then
    new_list v (*return*)
  else
    let head_next = head |> getnext and head_v = head |> getv in
    let rec append_unwrapped = fun ~(v: 'a) ~(cur: 'a list ref) ->
      match cur |> (!) with
      | Head (next, _)
      | Node (next, _) -> append_unwrapped ~v ~cur:next
      | Null ->
        cur := Node (ref Null, v);
        Head (head_next, head_v) |> ref (*return*)
    in append_unwrapped ~v ~cur:head_next

let size (head: 'a list ref) =
  let rec size_unwrapped = fun ~(cur: 'a list ref) ~(acc: int) ->
    match cur |> (!) with
    | Head (next, _)
    | Node (next, _) -> size_unwrapped ~cur:next ~acc:(acc+1) 
    | Null -> acc
  in
    if head = ref Null then 0
    else size_unwrapped ~cur:(head |> getnext) ~acc:1

let search (head: 'a list ref) (index: int) = 
  if index < 0 then failwith "search: invalid index";
  let rec search_unwrapped = fun ~(cur: 'a list ref) ~(index: int) ->
    match cur |> (!) with
    | Head (next, v)
    | Node (next, v) ->
      if index = 0 then v
      else search_unwrapped ~cur:next ~index:(index-1)
    | Null -> failwith "search: out of bounds"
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
  in
    if v = (head |> getv) then true
    else exists_unwrapped (head |> getnext)

let insert (head: 'a list ref) (v: 'a) (index: int) = 
  if index < 0 then failwith "insert: invalid index";
  if head = ref Null then new_list v (*return a list*)
  else if index = 0 then begin (*case: index=0*)
    let cycle_preventer = new_node (head |> getnext) (head |> getv) in (*new node with head value*)
      Head (cycle_preventer, v) |> ref end (*return a list*)
  else
    let rec insert_unwrapped = fun ~(cur: 'a list ref) ~(v: 'a) ~(index: int) ->
      match cur |> (!) with
      | Head (next, _)
      | Node (next, _) ->
        if index = 1 then begin
          next := Node (next |> getnext, v);
          Head (head |> getnext, head |> getv) |> ref (*return a list*) end
        else
          insert_unwrapped ~cur:next ~index:(index-1) ~v
      | Null -> failwith "insert: out of bounds";
    in insert_unwrapped ~cur:(head |> getnext) ~v ~index

let remove (head: 'a list ref) (index: int) = 
  if index < 0 then failwith "remove: invalid index";
  if index >= size head then failwith "remove: invalid index";
  match index with
  | 0 ->
    let newnext = head |> getnext |> getnext and newv = head |> getnext |> getv in 
      Head (newnext, newv) |> ref;
  | 1 ->
    let nextnext = head |> getnext |> getnext and head_v = head |> getv in 
      Head (nextnext, head_v) |> ref
  | _ ->
    let rec remove_unwrapped = fun ~(cur: 'a list ref) ~(index: int) ->
      let next = cur |> getnext and nextnext = cur |> getnext |> getnext
      and head_next = head |> getnext and head_v = head |> getv in 
        match nextnext |> (!) with (*=nextnext*)
        | Head (_, _)
        | Node (_, _) ->
          if index = 1 then begin
            next := !nextnext;
            Head (head_next, head_v) |> ref (*return*)
          end else
            remove_unwrapped ~cur:next ~index:(index-1)
        | Null ->
          next := Null;
          Head (head_next, head_v) |> ref (*return*)
    in remove_unwrapped ~cur:head ~index

let extend (head_one: 'a list ref) (head_two: 'a list ref) = 
  if head_one = ref Null then head_two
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
          Head (head_one_next, head_one_v) |> ref (*return*)
      in extend_unwrapped ~cur:head_one_next

let reverse (head: 'a list ref) =
  let revd_list: 'a list ref = ref Null in (*=arbitrary, mean-nothing value.*) 
  let rec reverse_unwrapped = fun ~(cur: 'a list ref) ~(p: 'a list ref) -> begin
    let next = cur |> getnext and nextnext = cur |> getnext |> getnext
    and next_v = cur |> getnext |> getv in
    match nextnext |> (!) with
    | Head (_, _)
    | Node (_, _) ->
      reverse_unwrapped ~cur:next ~p;
      let revd_next = p |> getnext in begin (*reference the last elem of reversed list*)
        revd_next := Node (cur, next_v);
        p := !revd_next; end (*keep a pointer on the last node of revd_list.*)
    | Null -> begin
      revd_list := Head (cur, next_v); (*As we traverse backwards, append the node we see to `revd_list`*)
      p := revd_list |> getnext |> (!); end (*keep a pointer on the last node of revd_list.*)
  end in begin
    match size head with
    | 0 -> revd_list
    | 1 -> head
    | 2 ->
      let first = search head 1 and second = search head 0 and empty_list = ref Null in
        append first empty_list |> append second
    | _ ->
      let _ = reverse_unwrapped ~cur:head ~p:(new_list (head |> getv)) in
        revd_list end

(*The second list in the partition has its first elem
on the index argument.*)
let partition (head: 'a list ref) (i_arg: int) =
  if size head <= i_arg then failwith "partition: invalid argument";
  let first: 'a list ref = ref Null and second: 'a list ref = ref Null in
  let rec partition_unwrapped = fun ~(cur: 'a list ref) ~(i: int) ->
    let next = cur |> getnext and cur_v = getv cur in
      match next |> (!) with
      | Null ->
        if i >= i_arg then second := (append cur_v second) |> (!);
      | Head (_, _)
      | Node (_, _) -> begin
        if i >= i_arg then second := (append cur_v second) |> (!);
        partition_unwrapped ~cur:next ~i:(i+1);
        if i < i_arg then first := (insert first cur_v 0) |> (!);
      end
  in
    if head = ref Null then failwith "partition: head is null"
    else let _ = partition_unwrapped ~cur:(head |> getnext) ~i:0 in
      ref Null |> append first |> append second (*return this*)
