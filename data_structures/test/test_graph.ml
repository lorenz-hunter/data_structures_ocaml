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
  Alcotest.(check string) "Connect" "correct" begin
    try
      let g = new_graph ('a', 0) and other_g = new_node ('b', 1) and third_g = new_node ('c', 2) in
        g := connect other_g g;
        third_g := connect third_g other_g;
        if exists (V other_g) (g |> getlist)
          && exists (V g) (other_g |> getlist)
          && exists (V other_g) (third_g |> getlist)
          && exists (V third_g) (other_g |> getlist) then "correct" else "incorrect" 
    with exn -> Printexc.to_string exn 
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
  Alcotest.(check string) "Disconnect" "correct" begin
    try
      let first_head = new_graph ('a', 0) and first_node = new_node ('b', 1)
      and second_head = new_graph ('c', 2) and second_node = new_node ('d', 3) in
        first_head := connect first_head first_node;
        second_head := connect second_head second_node;
        first_head := disconnect first_head first_node;
        second_head := disconnect second_node first_head;
        if size first_head = 0
          && size second_head = 0
          && size first_node = 0
          && size second_head = 0 then "correct" else "incorrect"
    with exn -> Printexc.to_string exn 
  end

let test_disconnect_4 () =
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

let test_size_3 () =
  Alcotest.(check string) "adjacencies have degree > 1, branching present" "correct" begin
    try
      let g = new_node ('a', 0) and g1 = new_node ('b', 1)
      and g2 = new_node ('c', 2) and g3 = new_node ('d', 3)
      and g4 = new_node ('e', 4) and g5 = new_node ('f', 5)
      and g6 = new_node ('g', 6) and g7 = new_node ('h', 7)
      and g8 = new_node ('i', 8) and g9 = new_node ('j', 9)
      and g10 = new_node ('k', 10) in begin 
        (*h=0*)
        g := connect g g1;
        g := connect g g2;
        (*h=1*)
        g1 := connect g1 g3;
        g1 := connect g1 g4;
        g2 := connect g2 g5;
        g2 := connect g2 g6;
        (*h=2*)
        g3 := connect g3 g7;
        g3 := connect g3 g8;
        g4 := connect g4 g9;
        g4 := connect g4 g10;
        if size g = 11 then "correct" else "incorrect"
      end
    with exn -> Printexc.to_string exn; 
  end

let test_size_4 () =
  Alcotest.(check string) "adjacencies have degree > 1, cycles present" "correct" begin
    try
      let g = new_node ('a', 0) and g1 = new_node ('b', 1)
      and g2 = new_node ('c', 2) and g3 = new_node ('d', 3)
      and g4 = new_node ('e', 4) and g5 = new_node ('f', 5)
      and g6 = new_node ('g', 6) and g7 = new_node ('h', 7)
      and g8 = new_node ('i', 8) and g9 = new_node ('j', 9)
      and g10 = new_node ('k', 10) in begin 
        (*h=0*)
        g := connect g g1;
        (*the cycle*)
        g1 := connect g1 g2;
        g2 := connect g2 g3;
        g3 := connect g3 g4;
        g4 := connect g4 g5;
        g5 := connect g5 g6;
        g6 := connect g6 g7;
        g7 := connect g7 g8;
        g8 := connect g8 g9;
        g9 := connect g9 g10;
        g10 := connect g10 g1;
        if size g = 11 then "correct" else "incorrect"
      end
    with exn -> Printexc.to_string exn; 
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

let test_traverse_to_2 () =
  Alcotest.(check char) "adjacencies have degree > 1, no branching" 'b' begin
    try
      let g = new_graph ('a', 0) and other_g = new_node ('b', 1) in
        g := connect other_g g;
        g := traverse_to g 1;
        g |> getpair |> fst;
    with _ -> 'f' 
  end

let test_traverse_to_3 () =
  Alcotest.(check string) "adjacencies have degree > 1, branching present" "correct" begin
    try
      let g = new_node ('a', 0) and g1 = new_node ('b', 1)
      and g2 = new_node ('c', 2) and g3 = new_node ('d', 3)
      and g4 = new_node ('e', 4) and g5 = new_node ('f', 5)
      and g6 = new_node ('g', 6) and g7 = new_node ('h', 7)
      and g8 = new_node ('i', 8) and g9 = new_node ('j', 9)
      and g10 = new_node ('k', 10) in begin 
        (*h=0*)
        g := connect g g1;
        g := connect g g2;
        (*h=1*)
        g1 := connect g1 g3;
        g1 := connect g1 g4;
        g2 := connect g2 g5;
        g2 := connect g2 g6;
        (*h=2*)
        g3 := connect g3 g7;
        g3 := connect g3 g8;
        g4 := connect g4 g9;
        g4 := connect g4 g10;
        (*traverse*)
        g := traverse_to g 10;
        if g |> getpair |> fst = 'k' then "correct" else "incorrect"
      end
    with exn -> Printexc.to_string exn; 
  end

let test_traverse_to_4 () =
  Alcotest.(check string) "adjacencies have degree > 1, cycles present" "correct" begin
    try
      let g = new_node ('a', 0) and g1 = new_node ('b', 1)
      and g2 = new_node ('c', 2) and g3 = new_node ('d', 3)
      and g4 = new_node ('e', 4) and g5 = new_node ('f', 5)
      and g6 = new_node ('g', 6) and g7 = new_node ('h', 7)
      and g8 = new_node ('i', 8) and g9 = new_node ('j', 9)
      and g10 = new_node ('k', 10) in begin 
        (*h=0*)
        g := connect g g1;
        (*the cycle*)
        g1 := connect g1 g2;
        g2 := connect g2 g3;
        g3 := connect g3 g4;
        g4 := connect g4 g5;
        g5 := connect g5 g6;
        g6 := connect g6 g7;
        g7 := connect g7 g8;
        g8 := connect g8 g9;
        g9 := connect g9 g10;
        g10 := connect g10 g1;
        if traverse_to g 5 = 'f' then "correct" else "incorrect"
      end
    with exn -> Printexc.to_string exn; 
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
      test_case "reverse order" `Quick test_disconnect_3
      test_case "argument not an adjacency" `Quick test_disconnect_4;
    ];
    "Size", [
      test_case "adjacencies have degree = 1" `Quick test_size_1;
      test_case "adjacencies have degree > 1, no branching" `Quick test_size_2;
      test_case "adjacencies have degree > 1, branching present" `Quick test_size_3;
      test_case "adjacencies have degree > 1, cycles present" `Quick test_size_4;
    ];
    "Traversal", [
      test_case "adjacencies have degree = 1" `Quick test_traverse_to_1;
      test_case "adjacencies have degree > 1, no branching" `Quick test_traverse_to_2;
      test_case "adjacencies have degree > 1, branching present" `Quick test_traverse_to_3;
      test_case "adjacencies have degree > 1, cycles present" `Quick test_traverse_to_4;
    ]
  ]