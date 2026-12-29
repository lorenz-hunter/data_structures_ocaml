open Set
open Your_list

(*helpers*)

let construct_v slist =
  let ret = null_node () in begin
    Stdlib.List.iter (fun x -> ret := append (V x) ret |> (!)) slist;
    ret end

let construct_l slist =
  let ret = null_node () in begin
    Stdlib.List.iter (fun x -> ret := append (L x) ret |> (!)) slist;
    ret end

let test_member_1 () =
  Alcotest.(check bool) "member" true begin
    try
      let list: 'a sll ref = null_node () in
        Stdlib.List.iter (fun x -> list := append (V x) list |> (!)) [1;2;3;4];
        let set: 'a set = {elems=list} in
          member (V 3) set
    with _ -> false end

let test_member_2 () =
  Alcotest.(check bool) "member" true begin
    try
      let list: 'a sll ref = null_node () in
        Stdlib.List.iter (fun x -> list := append (V x) list |> (!)) [1;2;3;4];
        let set: 'a set = {elems=list} in
          member (V 1) set
    with _ -> false end

let test_not_member_1 () =
  Alcotest.(check bool) "not member" false begin
    try
      let list: 'a sll ref = null_node () in
        Stdlib.List.iter (fun x -> list := append (V x) list |> (!)) [1;2;3;4];
        let set: 'a set = {elems=list} in
          not_member (V 4) set
    with _ -> false end

let test_not_member_2 () =
  Alcotest.(check bool) "not member" true begin
    try
      let list: 'a sll ref = null_node () in
        Stdlib.List.iter (fun x -> list := append (V x) list |> (!)) [1;2;3;4;5];
        let set: 'a set = {elems=list} in
          not_member (V 100) set
    with _ -> false end

let test_cardinality_1 () =
  Alcotest.(check int) "cardinality" 10 begin
    try
      let list: 'a sll ref = null_node () in
        Stdlib.List.iter (fun x -> list := append (V x) list |> (!)) [1;2;3;4;5;6;7;8;9;10];
        let set: 'a set = {elems=list} in
          cardinality set
    with _ -> -1 end

let test_cardinality_2 () =
  Alcotest.(check int) "cardinality" 0 begin
    try
      let list: 'a sll ref = null_node () in
        let set: 'a set = {elems=list} in
          cardinality set
    with _ -> -1 end

let test_is_ordered_1 () =
  Alcotest.(check bool) "is_ordered" true begin
    try
      let list: 'a sll ref = null_node () in
        Stdlib.List.iter (fun x -> list := append (V x) list |> (!)) [1;2;3;4;5;6;7;8;9;10];
        let set: 'a set = {elems=list} in
          is_ordered set
    with _ -> false end

let test_is_ordered_2 () =
  Alcotest.(check bool) "is_ordered" true begin
    try
      let list: 'a sll ref = null_node () in
        Stdlib.List.iter (fun x -> list := append (V x) list |> (!)) [1];
        let set: 'a set = {elems=list} in
          is_ordered set
    with _ -> false end

let test_is_ordered_3 () =
  Alcotest.(check bool) "is_ordered" true begin
    try
      let list: 'a sll ref = null_node () in
        Stdlib.List.iter (fun x -> list := append (V x) list |> (!)) [10;9;8;7;6;5;4;3;2;1];
        let set: 'a set = {elems=list} in
          not (is_ordered set)
    with _ -> false end

let test_is_ordered_4 () =
  Alcotest.(check bool) "is_ordered" true begin
    try
      let list: 'a sll ref = null_node () in
        Stdlib.List.iter (fun x -> list := append (V x) list |> (!)) [-1;0;1];
        let set: 'a set = {elems=list} in
          is_ordered set
    with _ -> false end

let test_union_1 () =
  Alcotest.(check string) "union" "correct" begin
    try
      let list1 = null_node () and list2 = null_node () and intended = null_node () in
        Stdlib.List.iter (fun x -> list1 := append (V x) list1 |> (!)) [1;2;3];
        Stdlib.List.iter (fun x -> list2 := append (V x) list2 |> (!)) [3;4;5];
        Stdlib.List.iter (fun x -> intended := append (V x) intended |> (!)) [1;2;3;4;5];
        let s1 = {elems=list1} and s2 = {elems=list2} and i_set = {elems=intended} in 
          if to_stdlist (union s1 s2) = to_stdlist i_set then "correct" else "incorrect"
    with exn -> Stdlib.raise exn end

let test_union_2 () =
  Alcotest.(check string) "union" "correct" begin
    try
      let list1 = null_node () and list2 = null_node () and intended = null_node () in
        Stdlib.List.iter (fun x -> list1 := append (V x) list1 |> (!)) [];
        Stdlib.List.iter (fun x -> list2 := append (V x) list2 |> (!)) [];
        Stdlib.List.iter (fun x -> intended := append (V x) intended |> (!)) [];
        let s1 = {elems=list1} and s2 = {elems=list2} and i_set = {elems=intended} in 
          if to_stdlist (union s1 s2) = to_stdlist i_set then "correct" else "incorrect"
    with exn -> Stdlib.raise exn end

let test_union_3 () =
  Alcotest.(check string) "union" "correct" begin
    try
      let list1 = null_node () and list2 = null_node () and intended = null_node () in
        Stdlib.List.iter (fun x -> list1 := append (V x) list1 |> (!)) [1];
        Stdlib.List.iter (fun x -> list2 := append (V x) list2 |> (!)) [2];
        Stdlib.List.iter (fun x -> intended := append (V x) intended |> (!)) [1;2];
        let s1 = {elems=list1} and s2 = {elems=list2} and i_set = {elems=intended} in 
          if to_stdlist (union s1 s2) = to_stdlist i_set then "correct" else "incorrect"
    with exn -> Stdlib.raise exn end

let test_union_4 () =
  Alcotest.(check string) "union" "correct" begin
    try
      let first = construct_l [construct_v [1;2;3]; construct_v [4;5;6]; construct_v [7;8;9]] |> new_full
      and second = construct_l [construct_v [7;8;9]; construct_v [10;11;12]; construct_v [13;14;15]] |> new_full
      and both = construct_l [construct_v [1;2;3]; construct_v [4;5;6]; construct_v [7;8;9]; construct_v [10;11;12]; construct_v [13;14;15]] |> new_full in
      if is_identical both.elems (union first second).elems then "correct" else "incorrect"
    with exn -> "failure: " ^ (Printexc.to_string exn) end

let test_intersection_1 () =
  Alcotest.(check string) "intersection" "correct" begin
    try
      let l1 = null_node () and l2 = null_node () and intended = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [1;2;3;4];
        Stdlib.List.iter (fun x -> l2 := append (V x) l2 |> (!)) [3;4;5;6];
        Stdlib.List.iter (fun x -> intended := append (V x) intended |> (!)) [3;4];
        let s1 = {elems=l1} and s2 = {elems=l2} and i_set = {elems=intended} in 
          if to_stdlist (intersection s1 s2) = to_stdlist i_set then "correct" else "incorrect"
    with exn -> Stdlib.raise exn end

let test_intersection_2 () =
  Alcotest.(check string) "intersection" "correct" begin
    try
      let l1 = null_node () and l2 = null_node () and intended = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [];
        Stdlib.List.iter (fun x -> l2 := append (V x) l2 |> (!)) [];
        Stdlib.List.iter (fun x -> intended := append (V x) intended |> (!)) [];
        let s1 = {elems=l1} and s2 = {elems=l2} and i_set = {elems=intended} in 
          if to_stdlist (intersection s1 s2) = to_stdlist i_set then "correct" else "incorrect"
    with exn -> Stdlib.raise exn end

let test_intersection_3 () =
  Alcotest.(check string) "intersection" "correct" begin
    try
      let l1 = null_node () and l2 = null_node () and intended = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [1];
        Stdlib.List.iter (fun x -> l2 := append (V x) l2 |> (!)) [2];
        Stdlib.List.iter (fun x -> intended := append (V x) intended |> (!)) [3];
        let s1 = {elems=l1} and s2 = {elems=l2} and i_set = {elems=intended} in 
          if to_stdlist (intersection s1 s2) = to_stdlist i_set then "incorrect" else "correct"
    with exn -> Stdlib.raise exn end

let test_intersection_4 () =
  Alcotest.(check string) "intersection" "correct" begin
    try
      let first = construct_l [construct_v [1;2;3]; construct_v [4;5;6]; construct_v [7;8;9]] |> new_full
      and second = construct_l [construct_v [7;8;9]; construct_v [10;11;12]; construct_v [13;14;15]] |> new_full in
      if is_identical (construct_l [construct_v [7;8;9]]) (intersection first second).elems then "correct" else "incorrect"
    with exn -> "failure: " ^ (Printexc.to_string exn) end


let test_difference_1 () =
  Alcotest.(check string) "difference" "correct" begin
    try
      let l1 = null_node () and l2 = null_node () and intended = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [1;2;3;4];
        Stdlib.List.iter (fun x -> l2 := append (V x) l2 |> (!)) [3;4;5;6];
        Stdlib.List.iter (fun x -> intended := append (V x) intended |> (!)) [1;2];
        let s1 = {elems=l1} and s2 = {elems=l2} and i_set = {elems=intended} in 
          if to_stdlist (difference s1 s2) = to_stdlist i_set then "correct" else "incorrect"
    with exn -> Stdlib.raise exn end

let test_difference_2 () =
  Alcotest.(check string) "difference" "correct" begin
    try
      let set1 = construct_l [construct_v [1;2]; construct_v [3;4]; construct_v [5;6]] |> new_full
      and set2 = construct_l [construct_v [3;4]; construct_v [5;6]; construct_v [7;8]] |> new_full
      and answer = construct_l [construct_v [1;2]] |> new_full in
      if is_identical (difference set1 set2).elems answer.elems then "correct" else "incorrect"
    with exn -> Stdlib.raise exn end

let test_sym_diff_1 () =
  Alcotest.(check string) "sym_diff" "correct" begin
    try
      let l1 = null_node () and l2 = null_node () and intended = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [1;2;3;4];
        Stdlib.List.iter (fun x -> l2 := append (V x) l2 |> (!)) [3;4;5;6];
        Stdlib.List.iter (fun x -> intended := append (V x) intended |> (!)) [1;2;5;6];
        let s1 = {elems=l1} and s2 = {elems=l2} and i_set = {elems=intended} in 
          if to_stdlist (sym_diff s1 s2) = to_stdlist i_set then "correct" else "incorrect"
    with exn -> Stdlib.raise exn end

let test_sym_diff_2 () =
  Alcotest.(check string) "sym_diff" "correct" begin
    try
      let set1 = construct_v [] |> new_full
      and set2 = construct_v [0] |> new_full
      and answer = construct_v [0] in
      if is_identical (sym_diff set1 set2).elems answer then "correct" else "incorrect"
    with exn -> Stdlib.raise exn end

let test_sym_diff_3 () =
  Alcotest.(check string) "sym_diff" "correct" begin
    try
      let set1 = construct_l [construct_v [1;2]; construct_v [3;4]; construct_v [5;6]; construct_v [7;8]; construct_v [9;10]] |> new_full
      and set2 = construct_l [construct_v [5;6]; construct_v [7;8]; construct_v [9;10]; construct_v [11;12]; construct_v [13;14]] |> new_full
      and answer = construct_l [construct_v [1;2]; construct_v [3;4]; construct_v [11;12]; construct_v [13;14]] in
        if is_identical (sym_diff set1 set2).elems answer then "correct" else "incorrect"
    with exn -> Stdlib.raise exn end

let test_is_subset_1 () =
  Alcotest.(check string) "is_subset" "correct" begin
    try
      let l1 = null_node () and l2 = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [1;2;3;4;5;6;7;8];
        Stdlib.List.iter (fun x -> l2 := append (V x) l2 |> (!)) [6;7];
        let s1 = {elems=l1} and s2 = {elems=l2} in
          if is_subset s2 s1 then "correct" else "incorrect"
    with _ -> "failure"
  end

let test_is_subset_2 () =
  Alcotest.(check string) "is_subset" "correct" begin
    try
      let l1 = null_node () and l2 = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [1;2;3;4;5;6;7;8];
        Stdlib.List.iter (fun x -> l2 := append (V x) l2 |> (!)) [6;7];
        let s1 = {elems=l1} and s2 = {elems=l2} in
          if is_subset s1 s2 then "incorrect" else "correct"
    with _ -> "failure"
  end

let test_is_subset_3 () =
  Alcotest.(check string) "is_subset" "correct" begin
    try
      let set1 = construct_l [construct_v [1;2]; construct_v [3;4]; construct_v [5;6]] |> new_full
      and set2 = construct_l [construct_v [1;2]] |> new_full in
        if is_subset set2 set1 = true then "correct" else "incorrect"
    with exn -> Printexc.to_string exn 
  end

let test_is_superset_1 () =
  Alcotest.(check string) "is_superset" "correct" begin
    try
      let l1 = null_node () and l2 = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [1;2;5];
        Stdlib.List.iter (fun x -> l2 := append (V x) l2 |> (!)) [2];
        let s1 = {elems=l1} and s2 = {elems=l2} in
          if is_superset s1 s2 then "correct" else "incorrect"
    with _ -> "failure"
  end

let test_is_superset_2 () =
  Alcotest.(check string) "is_superset" "correct" begin
    try
      let l1 = null_node () and l2 = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [1;2;5;8];
        Stdlib.List.iter (fun x -> l2 := append (V x) l2 |> (!)) [5;10;9];
        let s1 = {elems=l1} and s2 = {elems=l2} in
          if is_superset s1 s2 then "incorrect" else "correct"
    with _ -> "failure"
  end

let test_is_disjoint_1 () =
  Alcotest.(check string) "is_disjoint" "correct" begin
    try
      let l1 = null_node () and l2 = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [1;2;5];
        Stdlib.List.iter (fun x -> l2 := append (V x) l2 |> (!)) [8;10;11];
        let s1 = {elems=l1} and s2 = {elems=l2} in
          if is_disjoint s1 s2 then "correct" else "incorrect"
    with _ -> "failure"
  end

let test_is_disjoint_2 () =
  Alcotest.(check string) "is_disjoint" "correct" begin
    try
      let l1 = null_node () and l2 = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [1;2;5;8];
        Stdlib.List.iter (fun x -> l2 := append (V x) l2 |> (!)) [5;10;9];
        let s1 = {elems=l1} and s2 = {elems=l2} in
          if is_disjoint s1 s2 then "incorrect" else "correct"
    with _ -> "failure"
  end

let test_is_disjoint_3 () =
  Alcotest.(check string) "is_disjoint" "correct" begin
    try
      let set1 = construct_l [construct_v [1;2]; construct_v [3;4]; construct_v [5;6]] |> new_full
      and set2 = construct_l [construct_v [5;6]; construct_v [7;8]; construct_v [9;10]] |> new_full in
        if is_disjoint set1 set2 = false then "correct" else "incorrect"
    with exn -> Printexc.to_string exn 
  end

let test_rbs_1 () =
  Alcotest.(check string) "rbs" "correct" begin
    try
      let l1 = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [1;2;3;4];
        let s1 = {elems=l1} in
          if rbs 1 s1 = true then "correct" else "incorrect"
    with _ -> "failure"
  end

let test_rbs_2 () =
  Alcotest.(check string) "rbs" "correct" begin
    try
      let l1 = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [1];
        let s1 = {elems=l1} in
          if rbs 1 s1 = true then "correct" else "incorrect"
    with _ -> "failure"
  end

let test_rbs_3 () =
  Alcotest.(check string) "rbs" "correct" begin
    try
      let l1 = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [];
        let s1 = {elems=l1} in
          if rbs 1 s1 = false then "correct" else "incorrect"
    with _ -> "failure"
  end

let test_rbs_t_1 () =
  Alcotest.(check string) "rbs_t" "correct" begin
    try
      let l1 = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [
          (V "a", 0);
          (V "b", 1);
          (V "c", 2);
          (V "d", 3);
          (V "e", 4);
        ];
        let s1 = {elems=l1} in
          if rbs_t 2 s1 |> any_v = "c" then "correct" else "incorrect"
    with _ -> "failure"
  end

let test_rbs_t_2 () =
  Alcotest.(check string) "rbs_t" "correct" begin
    try
      let l1 = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [];
        let s1 = {elems=l1} in
          if rbs_t 2 s1 |> any_v = "c" then "incorrect" else "incorrect"
    with _ -> "correct"
  end

let test_rbs_t_3 () =
  Alcotest.(check string) "rbs_t" "correct" begin
    try
      let l1 = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [
          (V "a", 0);
          (V "b", 1);
          (V "c", 2);
          (V "d", 3);
          (V "e", 4);
        ];
        let s1 = {elems=l1} in
          if rbs_t 0 s1 |> any_v = "a" then "correct" else "incorrect"
    with _ -> "failure"
  end

let test_rbs_t_4 () =
  Alcotest.(check string) "rbs_t" "correct" begin
    try
      let l1 = null_node () in
        Stdlib.List.iter (fun x -> l1 := append (V x) l1 |> (!)) [
          (V "a", 0);
          (V "b", 1);
          (V "c", 2);
          (V "d", 3);
          (V "e", 4);
        ];
        let s1 = {elems=l1} in
          if rbs_t 4 s1 |> any_v = "e" then "correct" else "incorrect"
    with _ -> "failure"
  end

let () =
  let open Alcotest in
  run "Set" [
    "member", [
      test_case "test middle elem" `Quick test_member_1;
      test_case "test first elem" `Quick test_member_2
    ];
    "not member", [
      test_case "test end elem" `Quick test_not_member_1;
      test_case "test nonexistent elem" `Quick test_not_member_2
    ];
    "cardinality", [
      test_case "full set" `Quick test_cardinality_1;
      test_case "null node" `Quick test_cardinality_2
    ];
    "is_ordered", [
      test_case "ordered set of 10" `Quick test_is_ordered_1;
      test_case "ordered set of 1" `Quick test_is_ordered_2;
      test_case "unordered set" `Quick test_is_ordered_3;
      test_case "negative elems" `Quick test_is_ordered_4
    ];
    "union", [
      test_case "lists with an intersection" `Quick test_union_1;
      test_case "empty lists" `Quick test_union_2;
      test_case "lists with no intersection" `Quick test_union_3;
      test_case "sets of lists" `Quick test_union_4;
    ];
    "intersection", [
      test_case "intersection of size 2" `Quick test_intersection_1;
      test_case "intersection of empty lists" `Quick test_intersection_2;
      test_case "lists of 1, no intersection" `Quick test_intersection_3;
      test_case "sets of lists" `Quick test_intersection_4;
    ];
    "difference", [
      test_case "difference of 2" `Quick test_difference_1;
      test_case "sets of lists" `Quick test_difference_2
    ];
    "sym_diff", [
      test_case "lists with an intersection" `Quick test_sym_diff_1;
      test_case "one list of 0" `Quick test_sym_diff_2;
      test_case "list of lists with intersection" `Quick test_sym_diff_3;
    ];
    "is_subset", [
      test_case "is a subset" `Quick test_is_subset_1;
      test_case "not a subset" `Quick test_is_subset_2;
      test_case "is list(s) a subset" `Quick test_is_subset_3;
    ];
    "is_superset", [
      test_case "is a superset" `Quick test_is_superset_1;
      test_case "is not a superset" `Quick test_is_superset_2;
    ];
    "is_disjoint", [
      test_case "disjoint sets" `Quick test_is_disjoint_1;
      test_case "non-disjoint sets" `Quick test_is_disjoint_2;
      test_case "non-disjoint sets of lists" `Quick test_is_disjoint_3;
    ];
    "rbs", [
      test_case "list of 4" `Quick test_rbs_1;
      test_case "list of 1" `Quick test_rbs_2;
      test_case "empty list" `Quick test_rbs_3;
    ];
    "rbs_t", [
      test_case "Search middle index" `Quick test_rbs_t_1;
      test_case "Search empty list" `Quick test_rbs_t_2;
      test_case "Search first index" `Quick test_rbs_t_3;
      test_case "Search end index" `Quick test_rbs_t_4;
    ];
  ]
