open Your_list

type 'a stack = {layers: 'a list ref}

val layers : 'a stack -> 'a list ref

val empty_stack : unit -> 'a stack

val new_stack : 'a any -> 'a stack 

val push : 'a any -> 'a stack -> 'a stack

val pop : 'a stack -> 'a stack 

val peek : 'a stack -> 'a any

val is_empty : 'a stack -> bool