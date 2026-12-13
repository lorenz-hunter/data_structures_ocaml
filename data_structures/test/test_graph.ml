open List
open Graph

let test_connect_1 () =
  Alcotest.(check bool) "Graph" true begin
    try
      let g = new_graph ('a', 0) and other_g = new_node ('b', 1) in
        g := connect g other_g;
        if exists (V other_g) (g |> getlist) then true else false
    with _ -> false
  end

let test_connect_2 () =
  Alcotest.(check bool) "Graph" true begin
    try
      let g = new_graph ('a', 0) and other_g = new_node ('b', 1) and third_g = new_node ('c', 2) in
        g := connect g other_g;
        other_g := connect other_g third_g;
        if exists (V other_g) (g |> getlist) && exists (V third_g) (other_g |> getlist) then true else false
    with _ -> false
  end

let test_connect_3 () =
  Alcotest.(check string) "Graph" "correct" begin
    try
      let g = new_graph ('a', 0) and other_g = new_node ('b', 1) and third_g = new_node ('c', 2) in
        g := connect other_g g;
        other_g := connect third_g other_g;
        if exists (V other_g) (g |> getlist) && exists (V third_g) (other_g |> getlist) then "incorrect" else "incorrect" 
    with _ -> "correct" 
  end

let test_disconnect_1 () =
  Alcotest.(check string) "Graph" "correct" begin
     try
      let g = new_graph ('a', 0) and other_g = new_node ('b', 1) and third_g = new_node ('c', 2) in
        g := connect g other_g;
        other_g := connect other_g third_g;
        other_g := disconnect other_g third_g;
        if exists (V other_g) (g |> getlist) && not (exists (V third_g) (other_g |> getlist)) then "correct" else "incorrect" 
    with exn -> Printexc.to_string exn 
  end

let test_disconnect_2 () =
  Alcotest.(check string) "Graph" "correct" begin
     try
      let g = ref Null_g and other_g = new_node ('b', 1) in
        g := disconnect g other_g;
        "incorrect"
    with exn -> "correct" 
  end

let test_disconnect_3 () =
  Alcotest.(check string) "Graph" "correct" begin
     try
      let g = ref Null_g and adjacencies = [
        new_node ('a', 0);
        new_node ('b', 1);
        new_node ('c', 2);
        new_node ('d', 3);
      ] and other_g = new_node ('e', 4) in
        Stdlib.List.iter (fun x -> g := connect x g) adjacencies;
        g := disconnect other_g g;
        "correct"
    with exn -> Printexc.to_string exn 
  end

let test_size_1 () =
  Alcotest.(check int) "Graph" 5 begin
    try
      let g = new_node ('e', 4) and adjacencies = [
        new_node ('a', 0);
        new_node ('b', 1);
        new_node ('c', 2);
        new_node ('d', 3);
      ] in Stdlib.List.iter (fun x -> g := connect g x) adjacencies;
        size g
    with _ -> -1
  end

let test_size_1 () =
  Alcotest.(check int) "Graph" 5 begin
    try
      let g = new_node ('e', 4) and adjacencies = [
        new_node ('a', 0);
        new_node ('b', 1);
        new_node ('c', 2);
        new_node ('d', 3);
      ] in Stdlib.List.iter (fun x -> g := connect g x) adjacencies;
        size g 
    with _ -> -1
  end

let test_size_2 () =
  Alcotest.(check int) "Graph" 5 begin
    try
      let g = new_node ('a', 0) and g1 = new_node ('b', 1)
      and g2 = new_node ('c', 2) and g3 = new_node ('d', 3)
      and g4 = new_node ('e', 4) in begin 
        g := connect g g1;
        g1 := connect g1 g2;
        g2 := connect g2 g3; 
        g3 := connect g3 g4;
        size g
      end
    with _ -> -1
  end

let test_traverse_to_1 () =
  Alcotest.(check char) "Graph" 'b' begin
    try
      let g = new_graph ('a', 0) and other_g = new_node ('b', 1) in
        g := connect other_g g;
        g := traverse_to g 1;
        g |> getpair |> fst;
    with _ -> 'f' 
  end

let () =
  let open Alcotest in
  run "Graph" [
    "Connect", [
      test_case "Empty graph" `Quick test_connect_1;
      test_case "Non-empty graph" `Quick test_connect_2;
      test_case "reverse order" `Quick test_connect_3;
    ];
    "Disconnect", [
      test_case "non-empty graph" `Quick test_disconnect_1;
      test_case "empty graph" `Quick test_disconnect_2;
      test_case "argument not an adjacency" `Quick test_disconnect_3;
    ];
    "Size", [
      test_case "adjacencies have degree = 1" `Quick test_size_1;
      test_case "adjacencies have degree > 1" `Quick test_size_2;
    ];
    "Traversal", [
      test_case "adjacencies have degree=1" `Quick test_traverse_to_1;
    ]
  ]