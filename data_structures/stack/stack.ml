open Your_list

type 'a stack = {layers: 'a list ref}

let layers s = s.layers

let empty_stack () = {layers=null_node ()}

let new_stack (v: 'a any) = {layers=new_stub v}

let maxind stk = (size stk.layers) - 1

let push (v: 'a any) stk = {layers=append v stk.layers}

let pop stk = {layers=remove stk.layers (maxind stk)}

let peek stk =
  let m = maxind stk in
    if m >= 0 then
      search stk.layers m 
    else failwith "peek: empty stack"

let is_empty stk = (size stk.layers = 0)