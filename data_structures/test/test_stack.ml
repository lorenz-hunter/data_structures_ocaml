open Stack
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

let test_peek_1 () =
  Alcotest.(check bool) "peek" true begin
    try
      let stack = new_stack (V 0) in
        peek stack |> any_v = 0
    with _ -> false;
  end

let test_peek_2 () =
  Alcotest.(check bool) "peek" true begin
    try
      let stack = {layers=null_node ()} in (*empty stack*)
        not (peek stack |> any_v = 0)
    with _ -> true;
  end

let test_peek_3 () =
  Alcotest.(check string) "peek" "correct" begin
    try
      let stack = {layers=construct_l [construct_v [1;2]; construct_v [3;4]; construct_v [5;6]]} in 
        if is_identical (peek stack |> any_l) (construct_v [5;6]) then "correct" else "incorrect"
    with exn -> Printexc.to_string exn;
  end

let test_push_1 () =
  Alcotest.(check string) "push" "correct" begin
    try
      let stack = {layers=new_stub (V 0)} in
      let pushed = stack |> push (V 1) |> push (V 2) |> push (V 3) in
        if peek pushed |> any_v = 3 then "correct" else "incorrect"
    with exn -> Printexc.to_string exn;
  end

let test_push_2 () =
  Alcotest.(check string) "push" "correct" begin
    try
      let stack = {layers=null_node ()} in
      let pushed = stack |> push (V 1) |> push (V 2) |> push (V 3) in
        if peek pushed |> any_v = 3 then "correct" else "incorrect"
    with exn -> Printexc.to_string exn;
  end

let test_push_3 () =
  Alcotest.(check string) "push" "correct" begin
    try
      let stack = {layers=null_node ()}
      |> push (L (construct_v [1;2]))
      |> push (L (construct_v [3;4]))
      |> push (L (construct_v [5;6])) in
        if is_identical (peek stack |> any_l) (construct_v [5;6]) then "correct" else "incorrect"
    with exn -> Printexc.to_string exn;
  end

let test_pop_1 () =
  Alcotest.(check string) "pop" "correct" begin
    try
      let stack = {layers=null_node ()} in
      let popped = stack |> push (V 1) |> push (V 2) |> push (V 3) |> pop in
        if peek popped |> any_v = 2 then "correct" else "incorrect"
    with exn -> Printexc.to_string exn;
  end

let test_pop_2 () =
  Alcotest.(check string) "pop" "correct" begin
    try
      let stack = {layers=null_node ()} in
      if peek stack |> any_v = 0 then "failure" else "failure"
    with _ -> "correct" 
  end

let test_pop_3 () =
  Alcotest.(check string) "pop" "correct" begin
    try
      let stack = {layers=null_node ()}
      |> push (L (construct_v [1;2])) 
      |> push (L (construct_v [3;4])) 
      |> push (L (construct_v [5;6]))
      and answer = {layers=null_node ()}
      |> push (L (construct_v [1;2]))
      |> push (L (construct_v [3;4])) in
        if is_identical (pop stack |> layers) answer.layers then "correct" else "incorrect"
    with exn -> Printexc.to_string exn;
  end

let test_is_empty_1 () =
  Alcotest.(check string) "is_empty" "correct" begin
    try
      let stack = {layers=null_node ()} in
      if is_empty stack = true then "correct" else "incorrect"
    with _ -> "failure" 
  end

let test_is_empty_2 () =
  Alcotest.(check string) "is_empty" "correct" begin
    try
      let stack = {layers=null_node ()} |> push (V 0) |> push (V 1) |> push (V 2) in
      if is_empty stack = false then "correct" else "incorrect"
    with _ -> "failure" 
  end

let () =
  let open Alcotest in
  run "Stack" [
    "peek", [
      test_case "peek non-empty list" `Quick test_peek_1;
      test_case "peek empty list" `Quick test_peek_2;
      test_case "peek on list of lists" `Quick test_peek_3;
    ];
    "push", [
      test_case "push to non-empty list" `Quick test_push_1;
      test_case "push to empty list" `Quick test_push_2;
      test_case "push a list" `Quick test_push_3;
    ];
    "pop", [
      test_case "non-empty list" `Quick test_pop_1;
      test_case "pop from empty list" `Quick test_pop_2;
      test_case "pop a list" `Quick test_pop_3
    ];
    "is_empty", [
      test_case "empty list" `Quick test_is_empty_1;
      test_case "non-empty list" `Quick test_is_empty_2;
    ];
  ]