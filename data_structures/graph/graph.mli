open List

type 'a node = {v: 'a; adj: 'a node list}

type 'a graph = {root: 'a node list} (*if disconnected graph, size root > 1. else size root = 1.*)

type 'a head = {points_to: 'a node}