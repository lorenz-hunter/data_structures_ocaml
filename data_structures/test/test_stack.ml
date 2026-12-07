open Stack
open List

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
    ];
    "push", [
      test_case "push to non-empty list" `Quick test_push_1;
      test_case "push to empty list" `Quick test_push_2;
    ];
    "pop", [
      test_case "non-empty list" `Quick test_pop_1;
      test_case "pop from empty list" `Quick test_pop_2;
    ];
    "is_empty", [
      test_case "empty list" `Quick test_is_empty_1;
      test_case "non-empty list" `Quick test_is_empty_2;
    ];
  ]