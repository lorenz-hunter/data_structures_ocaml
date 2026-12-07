open Set

type 'a node = {v: 'a; adj: 'a node set}

type 'a graph = {roots: 'a node set; selected: 'a node list ref} (*if disconnected graph, size root > 1. else size root = 1.*)

type 'a head = {points_to: 'a node}

val connect : 'a head -> 'a node -> 'a head

val disconnect : 'a head -> 'a node -> 'a head

val add_root : 'a graph -> 'a node -> 'a graph

(*any functions can use 'selected' of a graph to determine which nodes to operate on.*)

