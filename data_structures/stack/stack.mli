open List

type 'a stack = {layers: 'a list ref}

val new_stack : 'a -> 'a stack 

val push : 'a -> 'a stack -> 'a stack

val pop : 'a stack -> 'a stack 

val peek : 'a stack -> 'a

val is_empty : 'a stack -> bool