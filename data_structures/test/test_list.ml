open List
open Set

(*helpers *)

let construct_v slist =
  let ret = null_node () in begin
    Stdlib.List.iter (fun x -> ret := append (V x) ret |> (!)) slist;
    ret end

let construct_l list_of_lists =
  let ret = null_node () in begin
    Stdlib.List.iter (fun x -> ret := append (L x) ret |> (!)) list_of_lists;
    ret end

let test_append_1 () =
  Alcotest.(check bool) "We can append to a null node" true begin
    try
      null_node () |> append (V 1) |> getv |> any_v = 1
    with _ -> false
  end

let test_size_1 () =
  Alcotest.(check int) "Size of a stub is 1" 1 begin
    try
      let list = new_stub (V 0) in ( 
        size list
      )
    with _ -> -1 
    end

let test_size_2 () =
  Alcotest.(check int) "Size of null is 0" 0 begin
    try
      let list = null_node () in ( 
        size list
      )
    with _ -> -1 
    end

let test_append_2 () =
  Alcotest.(check int) "Can append to a non-empty list" 5 begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        size list
      )
    with _ -> -1
  end

let test_append_3 () =
  Alcotest.(check int) "Can create a list of lists" 3 begin
    try
      let list = null_node () and first = null_node () and second = null_node () and third = null_node () in begin
        Stdlib.List.iter (fun x -> first := (append (V x) first) |> (!)) [0;1;2];
        Stdlib.List.iter (fun x -> second := (append (V x) second) |> (!)) [3;4;5];
        Stdlib.List.iter (fun x -> third := (append (V x) third) |> (!)) [6;7;8];
        Stdlib.List.iter (fun x -> list := (append (L x) list) |> (!)) [first;second;third];
        size list
      end
    with _ -> -1
  end

let test_search_1 () =
  Alcotest.(check int) "Can search a middle index" 3 begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        search list 3 |> any_v
      )
    with _ -> -1
  end

let test_search_2 () =
  Alcotest.(check bool) "Can search an end index" false begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        if (search list 5) |> any_v = 5 then true else false 
      )
    with _ -> false 
  end

let test_search_3 () =
  Alcotest.(check bool) "Can search the first index" false begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        if (search list (-1)) |> any_v = 5 then true else false
      )
    with _ -> false 
  end

let test_exists_1 () =
  Alcotest.(check string) "If empty list, `exists` returns false" "correct" begin
    try
      let list = null_node () in
        if exists (V 1) list = false then "correct" else "incorrect"
    with exn -> Printexc.to_string exn
  end

let test_exists_2 () =
  Alcotest.(check string) "If non-empty list, `exists` correctly returns false" "correct" begin
    try
      let list = null_node () in
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [0;1;2;3;4];
        if exists (V 5) list = false then "correct" else "incorrect"
    with exn -> Printexc.to_string exn
  end

let test_exists_3 () =
  Alcotest.(check string) "If non-empty list, `exists` correctly returns true" "correct" begin
    try
      let list = null_node () in
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [0;1;2;3;4];
        if exists (V 2) list = true then "correct" else "incorrect"
    with exn -> Printexc.to_string exn
  end

let test_exists_4 () =
  Alcotest.(check string) "If non-empty list, and search value is at end, `exists` correctly returns true" "correct" begin
    try
      let list = null_node () in
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [0;1;2;3;4];
        if exists (V 4) list = true then "correct" else "incorrect"
    with exn -> Printexc.to_string exn
  end

let test_exists_5 () =
  Alcotest.(check string) "Value not in list of 1" "correct" begin
    try
      let list = null_node () in
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [0];
        if exists (V 1) list = false then "correct" else "incorrect"
    with exn -> Printexc.to_string exn
  end

let test_exists_6 () =
  Alcotest.(check string) "Value in list of lists" "correct" begin
    try
      let list0 = null_node ()
      and list1 = construct_v [1;2;3]
      and list2 = construct_v [4;5;6]
      and list3 = construct_v [7;8;9] in begin
        list0 := construct_l [list1;list2;list3] |> (!);
        if exists (L list1) list0 && exists (L list2) list0 && exists (L list3) list0 then "correct" else "incorrect" end
    with exn -> Printexc.to_string exn
  end

let test_insert_1 () =
  Alcotest.(check int) "Correctly inserts to middle" 10 begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        list := insert list (*v*)(V 10) (*index*)3 |> (!);
        (search list 3) |> any_v
      )
    with _ -> -1
  end

let test_insert_2 () =
  Alcotest.(check int) "Correctly inserts to beginning" 0 begin
    try
      let list = new_stub (V 1) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [2;3;4];
        list := insert list (V 0) (*index*)0 |> (!);
        (search list 0) |> any_v
      )
    with _ -> -1
  end

let test_insert_3 () =
  Alcotest.(check int) "Correctly inserts to empty list" 0 begin
    try
      let list = null_node () in (
        list := insert list (V 0) (*index*)0 |> (!);
        (search list 0) |> any_v
      )
    with _ -> -1
  end

let test_insert_4 () =
  Alcotest.(check string) "Correctly inserts to end" "correct" begin
    try
      let list = null_node () in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [0;1;2;3;4];
        list := insert list (V 5) (*index*)5 |> (!);
        if search list 5 |> any_v = 5 then "correct" else "incorrect" 
      )
    with exn -> Printexc.to_string exn 
  end

let test_remove_1 () =
  Alcotest.(check int) "Correctly removes middle" 4 begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        list := remove list (*index*)3 |> (!);
        (search list 3) |> any_v
      )
    with _ -> -1
  end

let test_remove_2 () =
  Alcotest.(check int) "Correctly removes beginning" 1 begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        list := remove list 0 |> (!);
        (search list 0) |> any_v
      )
    with _ -> -1
  end

let test_remove_3 () =
  Alcotest.(check string) "Cannot remove nonexistent value" "correct" begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        list := remove list 10 |> (!);
        if (search list 3) |> any_v = 5 then "failure" else "failure"
      )
    with _ -> "correct"
  end

let test_remove_4 () =
  Alcotest.(check string) "Correctly removes end" "correct" begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        list := remove list 4 |> (!);
        if (search list 3) |> any_v = 3 then "correct" else "incorrect"
      )
    with _ -> "failure" 
  end

let test_remove_5 () =
  Alcotest.(check string) "Correctly removes from list of 1" "correct" begin
    try
      let list = new_stub (V 0) in (
        list := remove list 0 |> (!);
        if size list = 0 then "correct" else "incorrect"
      )
    with exn -> Printexc.to_string exn; 
  end

let test_extend_1 () =
  Alcotest.(check int) "Size of list4 + list3 is list7" 9 begin
    try
      let pair = (new_stub (V 0), new_stub (V 5)) in (
        Stdlib.List.iter (fun x -> (fst pair) := append (V x) (fst pair) |> (!)) [1;2;3;4];
        Stdlib.List.iter (fun x -> (snd pair) := append (V x) (snd pair) |> (!)) [6;7;8];
        let copy = extend (fst pair) (snd pair) in
          (size copy)
      )
    with _ -> -1
  end

let test_extend_2 () =
  Alcotest.(check int) "Correctly search middle index of ans" 7 begin
    try
      let pair = (new_stub (V 0), new_stub (V 5)) in (
        Stdlib.List.iter (fun x -> (fst pair) := append (V x) (fst pair) |> (!)) [1;2;3;4];
        Stdlib.List.iter (fun x -> (snd pair) := append (V x) (snd pair) |> (!)) [6;7;8];
        let copy = extend (fst pair) (snd pair) in
          (search copy 7) |> any_v
      )
    with _ -> -1
  end

let test_extend_3 () =
  Alcotest.(check string) "Two lists of 1 can extend" "correct" begin
    try
      let pair = (new_stub (V 0), new_stub (V 1)) in (
        let copy = extend (fst pair) (snd pair) in
          if search copy 0 |> any_v = 0 && search copy 1 |> any_v = 1 then "correct" else "incorrect"
      )
    with exn -> Printexc.to_string exn 
  end

let test_extend_4 () =
  Alcotest.(check string) "A list of 0 and a non-empty list can extend" "correct" begin
    try
      let l1 = construct_v [] and l2 = construct_v [0;1;2;3;4] in
        if search (extend l1 l2) 0 |> any_v = 0
          && search (extend l1 l2) 4 |> any_v = 4 then "correct" else "incorrect"
    with exn -> Printexc.to_string exn 
  end

let test_extend_5 () =
  Alcotest.(check string) "A list of 0 and a non-empty list can extend" "correct" begin
    try
      let l1 = construct_v [0;1;2;3;4] and l2 = construct_v [] in
        if search (extend l1 l2) 0 |> any_v = 0
          && search (extend l1 l2) 4 |> any_v = 4 then "correct" else "incorrect"
    with exn -> Printexc.to_string exn 
  end

let test_extend_6 () =
  Alcotest.(check string) "Lists of lists can extend and have correct element arrangement" "correct" begin
    try
      let first = null_node () and second = null_node () and third = null_node () and fourth = null_node ()
      and agg0 = null_node () and agg1 = null_node () in
        Stdlib.List.iter (fun x -> first := (append (V x) first) |> (!)) [0;1;2;3];
        Stdlib.List.iter (fun x -> second := (append (V x) second) |> (!)) [0;1;2;3];
        Stdlib.List.iter (fun x -> third := (append (V x) third) |> (!)) [0;1;2;3];
        Stdlib.List.iter (fun x -> fourth := (append (V x) fourth) |> (!)) [0;1;2;3];
        Stdlib.List.iter (fun x -> agg0 := (append (L x) agg0) |> (!)) [first;second];
        Stdlib.List.iter (fun x -> agg1 := (append (L x) agg1) |> (!)) [third;fourth];
        let final: 'a list ref = extend agg0 agg1 in
          if is_identical (search final 1 |> any_l) second && is_identical (search final 2 |> any_l) third then "correct" else "incorrect"
    with exn -> Printexc.to_string exn 
  end

let test_reverse_1 () =
  Alcotest.(check (list int)) "List of 10 can reverse and has correct element arrangement" [0; 9] begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4;5;6;7;8;9];
        let ret = reverse list in
          [(search ret 9 |> any_v); (search ret 0 |> any_v)]
      )
    with _ -> [-1] 
  end

let test_reverse_2 () =
  Alcotest.(check (list int)) "List of 3 can reverse and has correct elem arrangement" [0; 2] begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2];
        list := reverse list |> (!);
        [(search list 2) |> any_v; (search list 0 |> any_v)]
      )
    with _ -> [-1] 
  end

let test_reverse_3 () =
  Alcotest.(check string) "List of 0 can reverse" "correct" begin
    try
      let list = null_node () in (
        list := reverse list |> (!);
        if size list = 0 then "correct" else "incorrect" 
      )
    with exn -> Printex.to_string exn 
  end

let test_reverse_4 () =
  Alcotest.(check string) "List of 5 lists can reverse and has correct elem arrangement" "correct" begin
    try
      let list = null_node () in (
        let first = null_node () and second = null_node () 
        and third = null_node () and fourth = null_node () and fifth = null_node () in
          Stdlib.List.iter (fun x -> first := (append (V x) first) |> (!)) [1;2;3];
          Stdlib.List.iter (fun x -> second := (append (V x) second) |> (!)) [4;5;6];
          Stdlib.List.iter (fun x -> third := (append (V x) third) |> (!)) [7;8;9];
          Stdlib.List.iter (fun x -> fourth := (append (V x) fourth) |> (!)) [10;11;12];
          Stdlib.List.iter (fun x -> fifth := (append (V x) fifth) |> (!)) [13;14;15];
          list := list |> append (L first) |> append (L second) |> append (L third) |> append (L fourth) |> append (L fifth) |> (!);
          let ret = reverse list in
            if is_identical (search ret 0 |> any_l) fifth
              && is_identical (search ret 1 |> any_l) fourth
              && is_identical (search ret 2 |> any_l) third
              && is_identical (search ret 3 |> any_l) second
              && is_identical (search ret 4 |> any_l) first
            then "correct" else "incorrect" 
      )
    with exn -> Printexc.to_string exn 
  end

let test_partition_1 () =
  Alcotest.(check string) "List of 6 can partition correctly" "correct" begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4;5];
        let first: int stdlist = {elems=search (partition list 3) 0 |> any_l} |> to_list
        and second: int stdlist = {elems=search (partition list 3) 1 |> any_l} |> to_list in begin
          if [[0;1;2];[3;4;5]] = [first;second] then "correct" else "incorrect" end
      )
    with exn -> "failure: " ^ (Printexc.to_string exn)
  end

let test_partition_2 () =
  Alcotest.(check string) "List of 1 can partition" "correct" begin
    try
      let list = null_node () in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1];
        let first: int stdlist = {elems=search (partition list 0) 0 |> any_l} |> to_list
        and second: int stdlist = {elems=search (partition list 0) 1 |> any_l} |> to_list in
          if [[];[1]] = [first;second] then "correct" else "incorrect"
      )
    with exn -> "failure: " ^ (Printexc.to_string exn)
  end

let test_partition_3 () =
  Alcotest.(check string) "List of 0 cannot partition" "correct" begin
    try
      let list = null_node () in (
        let _ = {elems=search (partition list 0) 0 |> any_l} |> to_list in
          "failure"
      )
    with exn -> if Printexc.to_string exn = "Failure(\"partition: invalid argument\")" then "correct" else "incorrect" 
  end

let test_partition_4 () =
  Alcotest.(check string) "List of 5 lists can partition with correct arrangement" "correct" begin
    try
      let list = null_node () in begin
        let first = null_node () and second = null_node () 
        and third = null_node () and fourth = null_node () and fifth = null_node () in begin
          Stdlib.List.iter (fun x -> first := (append (V x) first) |> (!)) [1;2;3];
          Stdlib.List.iter (fun x -> second := (append (V x) second) |> (!)) [4;5;6];
          Stdlib.List.iter (fun x -> third := (append (V x) third) |> (!)) [7;8;9];
          Stdlib.List.iter (fun x -> fourth := (append (V x) fourth) |> (!)) [10;11;12];
          Stdlib.List.iter (fun x -> fifth := (append (V x) fifth) |> (!)) [13;14;15];
          list := list |> append (L first) |> append (L second) |> append (L third) |> append (L fourth) |> append (L fifth) |> (!);
          let zero = search (partition list 2) 0 |> any_l and one = search (partition list 2) 1 |> any_l in
            if is_identical (search zero 0 |> any_l) first
              && is_identical (search zero 1 |> any_l) second
              && is_identical (search one 0 |> any_l) third
              && is_identical (search one 1 |> any_l) fourth
              && is_identical (search one 2 |> any_l) fifth
            then "correct" else "incorrect"
        end
      end
    with exn -> "failure: " ^ (Printexc.to_string exn)
  end

let test_iter_1 () =
  Alcotest.(check string) "Can operate on a non-empty list correctly" "correct" begin
    let f = fun x ->
      match x |> (!) with
      | Null -> ()
      | Head (next, v) -> x := Head (next, v+1)
      | Node (next, v) -> x := Node (next, v+1)
      | Head_2 (_, _) | Node_2 (_, _) -> failwith "test_iter_1: should not get here"
    in try begin
      let list = null_node () and template = [V 0;V 1;V 2;V 3;V 4] in begin
        Stdlib.List.iter (fun x -> list := append x list |> (!)) template;
        List.iter list f; (*add one to each elem*)
        let rec unwrapped = fun l i -> begin (*Test if addition was correct*)
          match l |> (!) with
          | Null -> "correct"
          | Head (next, v)
          | Node (next, v) -> begin
            if v - 1 != (Stdlib.List.nth template i |> any_v) then "incorrect" 
            else unwrapped next (i+1)
          end
          | Head_2 (_, _) | Node_2 (_, _) -> failwith "test_iter_1: 2d list not allowed" end 
        in unwrapped list 0 end
      end with exn -> Printexc.to_string exn;
  end

let test_index_1 () =
  Alcotest.(check int) "Correctly acts on middle for list of V" 2 begin
    let list = null_node () and template = [V 0; V 1;V 2;V 3;V 4] in begin
      Stdlib.List.iter (fun x -> list := append x list |> (!)) template;
      index list (V 2)
    end
  end

let test_index_2 () =
  Alcotest.(check string) "Correctly acts on beginning, middle, and end for list of lists" "correct" begin
    try
      let first = construct_v [1;2;3] and second = construct_v [4;5;6] and third = construct_v [7;8;9]
      and fourth = construct_v [10;11;12] and fifth = construct_v [13;14;15] in begin
        let list = null_node ()
          |> append (L first)
          |> append (L second) 
          |> append (L third) 
          |> append (L fourth) 
          |> append (L fifth)
        in if index list (L first) = 0
          && index list (L second) = 1
          && index list (L third) = 2
          && index list (L fourth) = 3 
          && index list (L fifth) = 4 
        then "correct" else "incorrect"
      end
    with exn -> "failure: " ^ (Printexc.to_string exn)
  end

let () =
  let open Alcotest in
  run "List" [
    "append", [
      test_case "Append to null node" `Quick test_append_1;
      test_case "Append to non-empty list" `Quick test_append_2;
      test_case "Append 3 lists" `Quick test_append_3;
    ];
    "size", [
      test_case "Size of stub" `Quick test_size_1;
      test_case "Size of null node" `Quick test_size_2;
    ];
    "search", [
      test_case "Search middle index" `Quick test_search_1;
      test_case "Search end index" `Quick test_search_2;
      test_case "Search invalid index" `Quick test_search_3
    ];
    "exists", [
      test_case "Nonexistent value, null list" `Quick test_exists_1;
      test_case "Does not exist" `Quick test_exists_2;
      test_case "Middle of list" `Quick test_exists_3;
      test_case "End of list" `Quick test_exists_4;
      test_case "Value not in list of 1" `Quick test_exists_5;
      test_case "List of lists" `Quick test_exists_6;
    ];
    "insert", [
      test_case "Insert middle index" `Quick test_insert_1;
      test_case "Insert first index" `Quick test_insert_2;
      test_case "Insert to null node" `Quick test_insert_3;
      test_case "Insert to last index" `Quick test_insert_4;
    ];
    "remove", [
      test_case "Remove middle index" `Quick test_remove_1;
      test_case "Remove first index" `Quick test_remove_2;
      test_case "Remove out-of-bounds" `Quick test_remove_3;
      test_case "Remove last index" `Quick test_remove_4;
      test_case "remove 0, list of 1" `Quick test_remove_5;
      test_case "remove 0, list of 2" `Quick test_remove_5;
    ];
    "extend", [
      test_case "Lists of 3 & 4" `Quick test_extend_1;
      test_case "Lists of 3 & 4" `Quick test_extend_2;
      test_case "Lists of 1" `Quick test_extend_3;
      test_case "First list is empty" `Quick test_extend_4;
      test_case "Second list is empty" `Quick test_extend_5;
      test_case "List of 2 lists" `Quick test_extend_6;
    ];
    "reverse", [
      test_case "Reverse list of 10" `Quick test_reverse_1;
      test_case "Reverse list of 2" `Quick test_reverse_2;
      test_case "Reverse null node" `Quick test_reverse_3;
      test_case "Reverse list of lists" `Quick test_reverse_4;
    ];
    "partition", [
      test_case "List of 6" `Quick test_partition_1;
      test_case "List of 1" `Quick test_partition_2;
      test_case "Partition null node" `Quick test_partition_3;
      test_case "List of 5 lists" `Quick test_partition_4;
    ];
    "iter", [
      test_case "List of 5" `Quick test_iter_1;
    ];
    "index", [
      test_case "Search middle index" `Quick test_index_1;
      test_case "List of lists" `Quick test_index_2;
    ]
  ]