open Your_list

type 'a set = {elems: 'a list ref}

val new_set : 'a any -> 'a set

val new_full : 'a list ref -> 'a set

val to_list : 'a set -> 'a stdlist (*utility*)

val member : 'a any -> 'a set -> bool 

val not_member : 'a any -> 'a set -> bool

val cardinality : 'a set -> int

val is_ordered : 'a set -> bool

val union : 'a set -> 'a set -> 'a set

val intersection : 'a set -> 'a set -> 'a set

val difference : 'a set -> 'a set -> 'a set

val sym_diff : 'a set -> 'a set -> 'a set

val is_subset : 'a set -> 'a set -> bool

val is_superset : 'a set -> 'a set -> bool

val is_disjoint : 'a set -> 'a set -> bool

val rbs : int -> int set -> bool (*should be ('a any) set*)

val rbs_t : int -> ('a any * int) set -> 'a any