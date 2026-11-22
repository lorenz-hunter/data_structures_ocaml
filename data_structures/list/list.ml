type 'a stdlist = 'a list

type 'a list =
  | Null
  | Head of 'a list * 'a
  | Node of 'a list * 'a 

let getnext node =
  match node with
  | Null -> failwith "getnext: invalid argument"
  | Head (l, _) -> l 
  | Node (l, _) -> l 

let getv node =
  match node with
  | Null -> failwith "getv: invalid argument"
  | Head (_, v) -> v
  | Node (_, v) -> v 

let new_list v = Head (Null, v) 

let append (v: 'a) (head: 'a list) = 
  let rec append_unwrapped = fun ~(v: 'a) ~(next: 'a list) ~(c: 'a list ref) ->
    match next with
    | Head (nextnext, _)
    | Node (nextnext, _) -> append_unwrapped ~v:v ~next:nextnext ~c:(ref next)
    | Null ->
      c := Node (Null, v);
      head
  in append_unwrapped ~v:v ~next:(getnext head) ~c:(ref head)

let size (head: 'a list) =
  let rec size_unwrapped = fun ~(n: 'a list) ~(acc: int) ->
    match n with
    | Head (next, _)
    | Node (next, _) -> size_unwrapped ~n:next ~acc:(acc+1) 
    | Null -> acc
  in size_unwrapped ~n:head ~acc:0

let search (head: 'a list) (index: int) = 
  if index < 0 then failwith "search: invalid index";
  let rec search_unwrapped = fun ~(n: 'a list) ~(index: int) ->
    match n with
    | Head (next, v)
    | Node (next, v) ->
      if index = 0 then v
      else search_unwrapped ~n:next ~index:(index-1)
    | Null -> failwith "search: out of bounds"
  in search_unwrapped ~n:head ~index

(*Check if a value `v` exists in the list `ll`. Returns bool.*)
let exists (v: 'a) (head: 'a list) =
  let rec exists_unwrapped = fun (n: 'a list) (vlu: 'a) ->
    match n with
    | Head (next, v)
    | Node (next, v) ->
      if v = vlu then true
      else
        exists_unwrapped next v 
    | Null -> false 
  in exists_unwrapped head v

let insert (head: 'a list) (v: 'a) (index: int) = 
  if index < 0 then failwith "insert: invalid index";
  match head with
  | Head (node, _)
  | Node (node, _) -> (*base case*)
    if index = 0 then begin
      let cycle_preventer = Node (head |> getnext, head |> getv) in
        Head (cycle_preventer, v)
    end else
      let rec insert_unwrapped = fun ~(n: 'a list) ~(v: 'a) ~(index: int) ->
        match n with
        | Head (next, _)
        | Node (next, _) ->
          let m_next = ref next in (*mutable next*)
            if index = 1 then
              m_next := Node (n, v);
              if n = Head (next, v) then Head (next, v) (*return*)
            else
              insert_unwrapped ~n:next ~index:(index-1) ~v
        | Null -> failwith "insert: out of bounds";
      in insert_unwrapped ~n:head ~v ~index
  | Null -> new_list v

let remove (head: 'a list) (index: int) = 
  if index < 0 then failwith "remove: invalid index";
  if index >= size head then failwith "remove: invalid index";
  match index with
  | 0 ->
    let newnext = head |> getnext |> getnext and newv = head |> getnext |> getv in 
      Head (newnext, newv)
  | 1 ->
    let m_next = head |> getnext |> ref and nextnext = head |> getnext |> getnext in 
      m_next := nextnext; (*mutable next*)
      head
  | _ ->
    let rec remove_unwrapped = fun ~(n: 'a list) ~(index: int) ->
      match n |> getnext |> getnext with (*=nextnext*)
      | Head (next, _)
      | Node (next, _) ->
        let m_next = next |> ref and nextnext = next |> getnext in
          if index = 1 then begin
            m_next := nextnext; (*mutable next*)
            Head (head |> getnext, head |> getv) (*return*)
          end else
            remove_unwrapped ~n:next ~index:(index-1)
      | Null ->
        let m_next = n |> getnext |> ref in (*mutable next*)
          m_next := Null;
          Head (head |> getnext, head |> getv) (*return*)
    in remove_unwrapped ~n:head ~index

let extend (head_one: 'a list) (head_two: 'a list) = 
  let rec extend_unwrapped = fun ~(cur: 'a list) ~(prev: 'a list ref) ->
    match cur with
    | Head (next, _)
    | Node (next, _) ->
      extend_unwrapped  ~cur:next ~prev:(ref cur)
    | Null ->
      prev := Node (head_two |> getnext, prev |> (!) |> getv);
      head_one (*return*)
  in extend_unwrapped ~cur:(head_one |> getnext) ~prev:(ref head_one)

let reverse (head: 'a list) =
  let origin = ref Null in (*head = ref null*)
  let rec reverse_unwrapped = fun ~(n: 'a list) ~(p: 'a list) -> begin
    let next = n |> getnext
    and nextnext = n |> getnext |> getnext in
    match nextnext with
    | Head (_, _)
    | Node (_, _) ->
      reverse_unwrapped ~n:next ~p;
      let m_p_next = p |> getnext |> ref in begin (*keep a pointer on the last node of origin.*) (*mutable p_next*)
        m_p_next := Node (n |> getnext, n |> getv);
        let p_next = m_p_next |> (!) and m_p = ref p in
          m_p := p_next end
    | Null ->
      origin := Head (getnext next, getv next);
      let m_head_next = head |> getnext |> ref in begin (*mutable head_next*)
        m_head_next := Node (next, getv n);
        let m_p = ref p and head_next = m_head_next |> (!) in
          m_p := head_next end
  end in begin
    match size head with
    | 0 -> origin |> (!)
    | 1 -> head
    | 2 ->
      let first = search head 1 and second = search head 0 and ret = Null in
        append first ret |> append second
    | _ ->
      let p = Node (Null, getv head) in
      let _ = reverse_unwrapped ~n:head ~p in
        origin |> (!) end

(*The second list in the partition has its first elem
on the index argument.*)
let partition (head: 'a list) (i_arg: int) =
  (*base case*)
  if size head <= i_arg then failwith "partition: invalid argument";
  let first: 'a list ref = ref Null and second: 'a list ref = ref Null in
  let rec partition_unwrapped = fun ~(n: 'a list) ~(i: int) ->
    let next = n |> getnext in
      match next with
      | Null ->
        if i >= i_arg then begin
          let v = getv n in (second := append v !second); end
      | Head (_, _)
      | Node (_, _) -> begin
        if i >= i_arg then begin
          let v = getv n in (second := append v !second); end;
        partition_unwrapped ~n:next ~i:(i+1);
        if i < i_arg then begin
          let v = getv n in (first := insert !first v 0); end;
      end
  in let _ = partition_unwrapped ~n:head ~i:0 in
  let ret = Null |> append !first |> append !second in
    ret 