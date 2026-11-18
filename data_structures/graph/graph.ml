type node = {v: 'a; adj: 'a node sll}

type graph = {root: 'a node sll} (*if disconnected graph, size root > 1. else size root = 1.*)