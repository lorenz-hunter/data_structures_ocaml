open List
open Set

let test_append_1 () =
  Alcotest.(check bool) "Append" true begin
    try
      null_node () |> append (V 1) |> getv |> any_v = 1
    with _ -> false
  end

let test_size_1 () =
  Alcotest.(check int) "Size" 1 begin
    try
      let list = new_stub (V 0) in ( 
        size list
      )
    with _ -> -1 
    end

let test_size_2 () =
  Alcotest.(check int) "Size" 0 begin
    try
      let list = null_node () in ( 
        size list
      )
    with _ -> -1 
    end

let test_append_2 () =
  Alcotest.(check int) "Append" 5 begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        size list
      )
    with _ -> -1
  end

let test_search_1 () =
  Alcotest.(check int) "Search" 3 begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        search list 3 |> any_v
      )
    with _ -> -1
  end

let test_search_2 () =
  Alcotest.(check bool) "Search" false begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        if (search list 5) |> any_v = 5 then true else false 
      )
    with _ -> false 
  end

let test_search_3 () =
  Alcotest.(check bool) "Search" false begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        if (search list (-1)) |> any_v = 5 then true else false
      )
    with _ -> false 
  end

let test_exists_1 () =
  Alcotest.(check string) "Exists" "correct" begin
    try
      let list = null_node () in
        if exists (V 1) list = false then "correct" else "incorrect"
    with exn -> Printexc.to_string exn
  end

let test_exists_2 () =
  Alcotest.(check string) "Exists" "correct" begin
    try
      let list = null_node () in
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [0;1;2;3;4];
        if exists (V 5) list = false then "correct" else "incorrect"
    with exn -> Printexc.to_string exn
  end

let test_exists_3 () =
  Alcotest.(check string) "Exists" "correct" begin
    try
      let list = null_node () in
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [0;1;2;3;4];
        if exists (V 2) list = true then "correct" else "incorrect"
    with exn -> Printexc.to_string exn
  end

let test_exists_4 () =
  Alcotest.(check string) "Exists" "correct" begin
    try
      let list = null_node () in
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [0;1;2;3;4];
        if exists (V 4) list = true then "correct" else "incorrect"
    with exn -> Printexc.to_string exn
  end

let test_exists_5 () =
  Alcotest.(check string) "Exists" "correct" begin
    try
      let list = null_node () in
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [0];
        if exists (V 1) list = false then "correct" else "incorrect"
    with exn -> Printexc.to_string exn
  end

let test_insert_1 () =
  Alcotest.(check int) "Insert" 10 begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        list := insert list (*v*)(V 10) (*index*)3 |> (!);
        (search list 3) |> any_v
      )
    with _ -> -1
  end

let test_insert_2 () =
  Alcotest.(check int) "Insert" 0 begin
    try
      let list = new_stub (V 1) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [2;3;4];
        list := insert list (V 0) (*index*)0 |> (!);
        (search list 0) |> any_v
      )
    with _ -> -1
  end

let test_insert_3 () =
  Alcotest.(check int) "Insert" 0 begin
    try
      let list = null_node () in (
        list := insert list (V 0) (*index*)0 |> (!);
        (search list 0) |> any_v
      )
    with _ -> -1
  end

let test_remove_1 () =
  Alcotest.(check int) "Remove" 4 begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        list := remove list (*index*)3 |> (!);
        (search list 3) |> any_v
      )
    with _ -> -1
  end

let test_remove_2 () =
  Alcotest.(check int) "Remove" 1 begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        list := remove list 0 |> (!);
        (search list 0) |> any_v
      )
    with _ -> -1
  end

let test_remove_3 () =
  Alcotest.(check string) "Remove" "correct" begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        list := remove list 10 |> (!);
        if (search list 3) |> any_v = 5 then "failure" else "failure"
      )
    with _ -> "correct"
  end

let test_remove_4 () =
  Alcotest.(check string) "Remove" "correct" begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4];
        list := remove list 4 |> (!);
        if (search list 3) |> any_v = 3 then "correct" else "incorrect"
      )
    with _ -> "failure" 
  end

let test_remove_5 () =
  Alcotest.(check string) "Remove" "correct" begin
    try
      let list = new_stub (V 0) in (
        list := remove list 0 |> (!);
        if size list = 0 then "correct" else "incorrect"
      )
    with exn -> Printexc.to_string exn; 
  end

let test_remove_6 () =
  Alcotest.(check string) "Remove" "correct" begin
    try
      let list = new_stub (V 0) in (
        list := append (V 1) list |> (!);
        list := remove list 0 |> (!);
        if size list = 1 then "correct" else "incorrect"
      )
    with exn -> Printexc.to_string exn; 
  end

let test_extend_1 () =
  Alcotest.(check int) "Extend" 9 begin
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
  Alcotest.(check int) "Extend" 7 begin
    try
      let pair = (new_stub (V 0), new_stub (V 5)) in (
        Stdlib.List.iter (fun x -> (fst pair) := append (V x) (fst pair) |> (!)) [1;2;3;4];
        Stdlib.List.iter (fun x -> (snd pair) := append (V x) (snd pair) |> (!)) [6;7;8];
        let copy = extend (fst pair) (snd pair) in
          (search copy 7) |> any_v
      )
    with _ -> -1
  end

let test_reverse_1 () =
  Alcotest.(check (list int)) "Reverse" [0; 9] begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2;3;4;5;6;7;8;9];
        let ret = reverse list in
          [(search ret 9 |> any_v); (search ret 0 |> any_v)]
      )
    with _ -> [-1] 
  end

let test_reverse_2 () =
  Alcotest.(check (list int)) "Reverse" [0; 2] begin
    try
      let list = new_stub (V 0) in (
        Stdlib.List.iter (fun x -> list := (append (V x) list) |> (!)) [1;2];
        list := reverse list |> (!);
        [(search list 2) |> any_v; (search list 0 |> any_v)]
      )
    with _ -> [-1] 
  end

let test_reverse_3 () =
  Alcotest.(check string) "Reverse" "correct" begin
    try
      let list = null_node () in (
        list := reverse list |> (!);
        if size list = 0 then "correct" else "incorrect" 
      )
    with _ -> "failure" 
  end

let test_partition_1 () =
  Alcotest.(check string) "Partition" "correct" begin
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
  Alcotest.(check string) "Partition" "correct" begin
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
  Alcotest.(check string) "Partition" "correct" begin
    try
      let list = null_node () in (
        let _ = {elems=search (partition list 0) 0 |> any_l} |> to_list in
          "failure"
      )
    with exn -> if Printexc.to_string exn = "Failure(\"partition: invalid argument\")" then "correct" else "incorrect" 
  end

let test_iter_1 () =
  Alcotest.(check string) "Iter" "correct" begin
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
  Alcotest.(check int) "Index" 2 begin
    let list = null_node () and template = [V 0; V 1;V 2;V 3;V 4] in begin
      Stdlib.List.iter (fun x -> list := append x list |> (!)) template;
      index list (V 2)
    end
  end

let () =
  let open Alcotest in
  run "List" [
    "append", [
      test_case "Append to null node" `Quick test_append_1;
      test_case "Append to list" `Quick test_append_2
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
    ];
    "insert", [
      test_case "Insert middle index" `Quick test_insert_1;
      test_case "Insert first index" `Quick test_insert_2;
      test_case "Insert to null node" `Quick test_insert_3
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
      test_case "Size test" `Quick test_extend_1;
      test_case "Search test" `Quick test_extend_2;
    ];
    "reverse", [
      test_case "Reverse list of 10" `Quick test_reverse_1;
      test_case "Reverse list of 2" `Quick test_reverse_2;
      test_case "Reverse null node" `Quick test_reverse_3;
    ];
    "partition", [
      test_case "List of 6" `Quick test_partition_1;
      test_case "List of 1" `Quick test_partition_2;
      test_case "Partition null node" `Quick test_partition_3;
    ];
    "iter", [
      test_case "List of 5" `Quick test_iter_1;
    ];
    "index", [
      test_case "Search middle index" `Quick test_index_1;
    ]
  ]