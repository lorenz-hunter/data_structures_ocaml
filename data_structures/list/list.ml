type 'a stdlist = 'a list

type 'a list =
  | Null
  | Head of 'a list ref * 'a 
  | Node of 'a list ref * 'a
  | Head_2 of 'a list ref * 'a list ref
  | Node_2 of 'a list ref * 'a list ref

type 'a any = V of 'a | L of 'a list ref 

let rec is_identical = fun (head_1: 'a list ref) (head_2: 'a list ref) -> 
  let rec iter = fun cur_1 cur_2 ->
    match !cur_1, !cur_2 with
    | Null, Null -> true (*return bool*)
    | Head (next_1, v1), Head (next_2, v2)
    | Node (next_1, v1), Node (next_2, v2) ->
      if v1 != v2 then false
      else 
        iter next_1 next_2
    | Head_2 (next_1, l1), Head_2 (next_2, l2)
    | Node_2 (next_1, l1), Node_2 (next_2, l2) ->
      if not (is_identical l1 l2) then false
      else
        iter next_1 next_2
    | Null, _ | _, Null -> false
    | _, _ -> failwith "is_identical: one arg is 1d, the other is 2d"
  in iter head_1 head_2

let any_v v =
  match v with
  | V something -> something
  | L _ -> failwith "any_v: invalid argument"

let any_l l =
  match l with
  | V _ -> failwith "any_l: invalid argument" 
  | L something -> something

let getnext (arg: 'a list ref) =
  match arg |> (!) with
  | Null -> failwith "getnext: null node"
  | Node (l, _)
  | Head (l, _)
  | Head_2 (l, _)
  | Node_2 (l, _) -> l (*invariably returns 'a list ref*)

let getv (arg: 'a list ref) =
  match arg |> (!) with
  | Null -> failwith "getv: null node"
  | Node (_, v) 
  | Head (_, v) -> V v
  | Head_2 (_, l)
  | Node_2 (_, l) -> L l (*returns 'a any*)

(*Return true if arg is a 1d list, false otherwise*)
let typ (arg: 'a list ref) =
  if !arg = Null then failwith "typ: arg is null"
  else
    match arg |> getv with
    | V _ -> true 
    | L _ -> false

let null_node () = ref Null

let new_stub (arg: 'a any) =
  match arg with
  | V v -> Head (null_node (), v) |> ref (*return 'a list ref*)
  | L l -> Head_2 (null_node (), l) |> ref (*return 'a list ref*)

let new_list next (arg: 'a any) =
  match arg with
  | V v -> Head (next, v) |> ref (*return 'a list ref*)
  | L l -> Head_2 (next, l) |> ref (*return 'a list ref*)

let new_node next (arg: 'a any) =
  match arg with
  | V v -> Node (next, v) |> ref (*return 'a list ref*)
  | L l -> Node_2 (next, l) |> ref (*return 'a list ref*)

let append (arg: 'a any) (head: 'a list ref) =
  if head = null_node () then
    new_stub arg (*return*)
  else let head_next = head |> getnext and head_v = head |> getv and head_is_1d = typ head in
    let rec append_unwrapped = fun ~(arg: 'a any) ~(cur: 'a list ref) ->
      match cur |> (!) with
      | Head (next, _)
      | Node (next, _)
      | Head_2 (next, _)
      | Node_2 (next, _) -> append_unwrapped ~arg ~cur:next
      | Null ->
        match arg, head_is_1d with
        | V v, true ->
          cur := Node (null_node (), v); (*traverse to end of list, then make last node the new one.*)
          new_list head_next head_v (*return 'a list ref*)
        | L l, false ->
          cur := Node_2 (null_node (), l); (*traverse to end of list, then make last node the new one.*)
          new_list head_next head_v (*return 'a list ref*)
        | _, _ -> failwith "append: type mismatch"
    in append_unwrapped ~arg ~cur:head_next

let size (head: 'a list ref) =
  let rec size_unwrapped = fun ~(cur: 'a list ref) ~(acc: int) ->
    match cur |> (!) with
    | Head (next, _)
    | Node (next, _)
    | Head_2 (next, _)
    | Node_2 (next, _) -> size_unwrapped ~cur:next ~acc:(acc+1)  
    | Null -> acc (*return int*)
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
      if index = 1 then
        V v (*return any*)
      else search_unwrapped ~cur:next ~index:(index-1)
    | Head_2 (next, l)
    | Node_2 (next, l) ->
      if index = 1 then
        L l (*return any*)
      else search_unwrapped ~cur:next ~index:(index-1)
    | Null -> failwith "search: out of bounds"
  in 
    if index = 0 then head |> getv
    else search_unwrapped ~cur:(head |> getnext) ~index

(*Check if a value `v` exists in the list `ll`. Returns bool.*)
let exists (arg: 'a any) (head: 'a list ref) =
  let rec exists_unwrapped = fun (cur: 'a list ref) ->
    match cur |> (!) with
    | Head (next, cur_v)
    | Node (next, cur_v) ->
      if arg |> any_v = cur_v then true
      else
        exists_unwrapped next
    | Head_2 (next, cur_l)
    | Node_2 (next, cur_l) ->
      if is_identical (arg |> any_l) cur_l then true
      else
        exists_unwrapped next
    | Null -> false 
  in
    if head = null_node () then false
    else
      match !head with
      | Head (next, head_v) ->
        if (arg |> any_v) = head_v then true
        else exists_unwrapped next 
      | Head_2 (next, head_l) -> begin
        Format.printf "typ head_l=%b\tsize head_l=%d\n" (typ head_l) (size head_l);
        Format.printf "typ (arg |> any_l)=%b\tsize (arg |> any_l)=%d\n" (arg |> any_l |> typ) (arg |> any_l |> size);
        if is_identical (arg |> any_l) head_l then true
        else exists_unwrapped next end
      | _ -> failwith "exists: argument list was not a head"

(*After inserting, the argument value has the index you specify*)
let insert (head: 'a list ref) (arg: 'a any) (index: int) = 
  if index < 0 then failwith "insert: invalid index";
  if head = null_node () then new_stub arg (*return a list*)
  else if index = 0 then begin (*case: index=0*)
    let cycle_preventer = new_node (head |> getnext) (head |> getv) in (*new node with head value*)
      new_list cycle_preventer arg end (*return*)
  else
    let head_next: 'a list ref = head |> getnext and head_v: 'a any = head |> getv in
    let rec insert_unwrapped = fun ~(cur: 'a list ref) ~(index: int) ->
      match cur |> (!) with
      | Head (next, _)
      | Node (next, _) -> begin 
        match arg with
        | V v -> begin
          if next = ref Null && index = 2 then begin (*append*)
            next := Node (ref Null, arg |> any_v);
            new_list head_next head_v end (*return*)
          else if index = 2 then begin
            next := Node (next |> getnext, v);
            new_list head_next head_v end (*return*) 
          else
            insert_unwrapped ~cur:next ~index:(index-1) end
        | L _ -> failwith "insert: argument list is 1d, but arg is 'a list ref" end
      | Head_2 (next, _)
      | Node_2 (next, _) -> begin
        match arg with
        | V _ -> failwith "insert: argument list is 2d, bug arg is 'a"
        | L l -> begin
          if index = 2 && next = ref Null then begin (*append*)
            next := Node_2 (ref Null, arg |> any_l);
            new_list head_next head_v end (*return*)
          else if index = 2 then begin
            next := Node_2 (next |> getnext, l);
            new_list head_next head_v end (*return*) 
          else
            insert_unwrapped ~cur:next ~index:(index-1) end end
      | Null -> failwith "insert: out of bounds";
    in insert_unwrapped ~cur:head_next ~index

let remove (head: 'a list ref) (index: int) = 
  if index < 0 then failwith "remove: invalid index";
  if index >= size head then failwith "remove: invalid index";
  match index with
  | 0 ->
    if size head > 2 then
      let newnext = head |> getnext |> getnext and newv = head |> getnext |> getv in 
        new_list newnext newv (*return 'a list ref*)
    else if size head = 2 then
      let newnext = head |> getnext and newv = head |> getnext |> getv in
        new_list newnext newv (*return 'a list ref*)
    else if size head = 1 then
      null_node () (*return 'a list ref*)
    else failwith "remove: cannot remove from empty list"
  | 1 ->
    if size head > 2 then 
      let nextnext = head |> getnext |> getnext and head_v = head |> getv in
        new_list nextnext head_v (*return 'a list ref*)
    else if size head = 2 then
      Head (ref Null, head |> getv |> any_v) |> ref
    else failwith "remove: invalid index"
  | _ ->
    let rec remove_unwrapped = fun ~(cur: 'a list ref) ~(index: int) ->
      let next = cur |> getnext and nextnext = cur |> getnext |> getnext
      and head_next = head |> getnext and head_v = head |> getv in 
        match nextnext |> (!) with (*=nextnext*)
        | Head (_, _)
        | Node (_, _)
        | Head_2 (_, _)
        | Node_2 (_, _) ->
          if index = 1 then begin
            next := !nextnext;
            new_list head_next head_v (*return 'a list ref*)
          end else
            remove_unwrapped ~cur:next ~index:(index-1)
        | Null ->
          next := Null;
          new_list head_next head_v (*return 'a list ref*)
    in remove_unwrapped ~cur:head ~index

let extend (head_one: 'a list ref) (head_two: 'a list ref) = 
  if head_one = null_node () then head_two (*head_one is empty*)
  else if size head_one = 1 then (*case: head_one is a stub*)
    match !head_two with
    | Null -> head_one
    | _ -> new_list (head_two) (head_one |> getv)
  else (*recursive case*)
    let rec extend_unwrapped = fun ~(cur: 'a list ref) ->
      match cur |> (!) with
      | Head (cur_next, _)
      | Node (cur_next, _) -> begin (*i.e. this list is one-dimensional*)
        match head_two |> (!) with 
        | Null -> head_one
        | Head (_, _) ->
          if cur_next = null_node () then begin
            cur_next := Node (head_two |> getnext, head_two |> getv |> any_v);
            new_list (head_one |> getnext) (head_one |> getv); end
          else extend_unwrapped ~cur:cur_next
        | _ -> failwith "extend: list arguments may not have same dimension, or head_two is neither head nor null." end 
      | Head_2 (cur_next, _)
      | Node_2 (cur_next, _) -> begin (*i.e. this list is two-dimensional*)
        match head_two |> (!) with
        | Null -> head_one
        | Head_2 (_, _) ->
          if cur_next = null_node () then begin
            cur_next := Node_2 (head_two |> getnext, head_two |> getv |> any_l);
            new_list (head_one |> getnext) (head_one |> getv); end
          else extend_unwrapped ~cur:cur_next
        | _ -> failwith "extend: list arguments may not have same dimension, or head_two is neither head nor null." end
      | Null -> failwith "extend: cur is null" 
    in extend_unwrapped ~cur:head_one

let reverse (head: 'a list ref) =
  let revd_list: 'a list ref = null_node () in (*=arbitrary, mean-nothing value.*) 
  let rec reverse_unwrapped = fun ~(cur: 'a list ref) ~(p: 'a list ref) -> begin
    let next = cur |> getnext and nextnext = cur |> getnext |> getnext
    and next_any: 'a any = cur |> getnext |> getv and cur_any: 'a any = cur |> getv
    and head_is_1d: bool = typ head in
      match nextnext |> (!) with
      | Head (_, _)
      | Node (_, _) ->
        begin
          reverse_unwrapped ~cur:next ~p;
          let revd_next = p |> getnext in begin (*reference the last elem of reversed list*)
            revd_next := Node (null_node (), cur_any |> any_v);
            p := p |> getnext |> (!) end (*keep a pointer on the last node of revd_list.*)
        end
      | Head_2 (_, _)
      | Node_2 (_, _) ->
        begin
          reverse_unwrapped ~cur:next ~p;
          let revd_next = p |> getnext in begin (*reference the last elem of reversed list*)
            revd_next := Node_2 (null_node (), cur_any |> any_l);
            p := p |> getnext |> (!) end (*keep a pointer on the last node of `revd_list`.*)
        end
      | Null ->
        begin
          if head_is_1d then
            begin revd_list := Head (cur, next_any |> any_v); (*As we traverse backwards, append the node we see to `revd_list`*)
            p := revd_list |> getnext |> (!) end (*keep a pointer on the last node of revd_list.*)
          else
            begin revd_list := Head_2 (cur, next_any |> any_l); (*As we traverse backwards, append the node we see to `revd_list`*)
            p := revd_list |> getnext |> (!) end (*keep a pointer on the last node of `revd_list`.*)
        end
  end in begin
    match size head with
    | 0 -> revd_list
    | 1 -> head
    | 2 ->
      let first = search head 1 and second = search head 0 and empty_list = null_node () in
        append first empty_list |> append second
    | _ ->
      let _ = reverse_unwrapped ~cur:head ~p:(new_stub (head |> getv)) in
        revd_list end (*return 'a list ref*)

(*The second list in the partition has its first elem
on the index argument.*)
let partition (head: 'a list ref) (i_arg: int) =
  if size head <= i_arg then failwith "partition: invalid argument";
  let first: 'a list ref = null_node () and second: 'a list ref = null_node () in
  let rec partition_unwrapped = fun ~(cur: 'a list ref) ~(i: int) ->
    let next = cur |> getnext and cur_v: 'a any = getv cur in
      match next |> (!) with
      | Null ->
        if i >= i_arg then (second := (append cur_v second) |> (!));
      | Head (_, _)
      | Node (_, _)
      | Head_2 (_, _)
      | Node_2 (_, _) ->
        begin
          if i >= i_arg then (second := (append cur_v second) |> (!));
          partition_unwrapped ~cur:next ~i:(i+1); (*on way to Null, only mutate second. on way back, only mutate first.*)
          if i < i_arg then (first := (insert first cur_v 0) |> (!));
        end
  in
    if head = null_node () then failwith "partition: head is null"
    else begin
      let _ = partition_unwrapped ~cur:head ~i:0 in (*mutate first, second*)
      null_node () |> append (L first) |> append (L second) (*return this*)
    end

let rec iter (l: 'a list ref) (func: ('a list ref -> unit)) =
  match l |> (!) with
  | Head (next, cur)
  | Node (next, cur) ->
    func l;
    iter next func 
  | Head_2 (_, _)
  | Node_2 (_, _) -> failwith "iter: does not take 2d lists"
  | Null -> () (*return unit*) 

let rec index ?(acc:int=0) (l: 'a list ref) (v: 'a any)  =
  match v with
  | V arg_v -> begin
    match l |> (!) with
    | Head (next, cur_v)
    | Node (next, cur_v) ->
      if cur_v = arg_v then acc
      else index next (V arg_v) ~acc:(acc+1)  
    | Head_2 (_, _)
    | Node_2 (_, _) -> failwith "index: `v` argument is 1d, `l` argument is 2d"
    | Null -> failwith "index: argument elem not in list" end
  | L arg_l -> begin
    match l |> (!) with
    | Head (_, _)
    | Node (_, _) -> failwith "index: `v` argument is 2d, `l` argument is 1d"
    | Head_2 (next, cur_l)
    | Node_2 (next, cur_l) -> 
      if is_identical cur_l arg_l then acc
      else index next (L arg_l) ~acc:(acc+1)  
    | Null -> failwith "index: argument elem not in list" end