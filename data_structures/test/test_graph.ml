open Your_list
open Graph

let construct_v ssll =
  let ret = null_node () in begin
    Stdlib.List.iter (fun x -> ret := append (V x) ret |> (!)) ssll;
    ret end

let construct_l ssll =
  let ret = null_node () in begin
    Stdlib.List.iter (fun x -> ret := append (L x) ret |> (!)) ssll;
    ret end

let test_eq_1 () =
  Alcotest.(check string) "Graph" "correct" begin
    try
      let g1 = new_graph ('a', 0) and g2 = new_graph ('a', 0) in
        if g1 = g2 then "correct" else "incorrec"
    with exn -> Printexc.to_string exn 
  end

let test_eq_2 () =
  Alcotest.(check string) "Graph" "correct" begin
    try
      let g1 = new_graph ('a', 0) and g2 = new_graph ('b', 0) in
        if g1 != g2 then "correct" else "incorrect"
    with exn -> Printexc.to_string exn 
  end

let test_eq_3 () =
  Alcotest.(check string) "Graph" "correct" begin
    try
      let g1 = new_graph ('a', 0) and g2 = new_node ('a', 0) in
        if g1 != g2 then "correct" else "incorrect"
    with exn -> Printexc.to_string exn 
  end

let test_connect_1 () =
  Alcotest.(check string) "Graph" "correct" begin
    try
      let g = new_graph ('a', 0) and other_g = new_node ('b', 1) in begin
        connect g other_g;
        if is_in other_g (g |> getsll) then "correct" else "correct" end
    with exn -> Printexc.to_string exn 
  end

let test_connect_2 () =
  Alcotest.(check string) "Connect to Null" "correct" begin
    try
      let g = new_graph ('a', 0) and other_g = ref Null_g in begin
        connect g other_g;
        "failure" end
    with exn -> if Printexc.to_string exn = "Failure(\"connect: attempt to connect to null\")" then "correct" else "incorrect"
  end

let test_connect_3 () =
  Alcotest.(check string) "Head not in Graph" "correct" begin
    try
      let g = new_node ('a', 0) and other_g = new_node ('b', 1) in begin
        connect g other_g;
        "failure" end
    with exn ->
      if Printexc.to_string exn = "Failure(\"connect: head not in graph\")" then "correct" else
        "incorrect - " ^ Printexc.to_string exn;
  end

let test_connect_4 () =
  Alcotest.(check string) "Graph" "correct" begin
    try
      let g = new_graph ('a', 0) and other_g = new_node ('b', 1) and third_g = new_node ('c', 2) in begin
        connect g other_g;
        connect other_g third_g;
        if is_in other_g (g |> getsll) && is_in third_g (other_g |> getsll) then "correct" else "incorrect" end
    with exn -> Printexc.to_string exn 
  end

let test_connect_5 () =
  Alcotest.(check string) "Connect" "correct" begin
    try
      let g = new_graph ('a', 0) and other_g = new_node ('b', 1) and third_g = new_node ('c', 2) in begin
        connect other_g g;
        connect third_g other_g;
        if is_in other_g (g |> getsll)
          && is_in g (other_g |> getsll)
          && is_in other_g (third_g |> getsll)
          && is_in third_g (other_g |> getsll) then "correct" else "incorrect"  end
    with exn -> Printexc.to_string exn 
  end

let test_disconnect_1 () =
  Alcotest.(check string) "Graph" "correct" begin
     try
      let g = new_graph ('a', 0) and other_g = new_node ('b', 1) and third_g = new_node ('c', 2) in begin
        connect g other_g;
        connect other_g third_g;
        disconnect other_g third_g;
        if is_in other_g (g |> getsll) && not (is_in third_g (other_g |> getsll)) then "correct" else "incorrect" end
    with exn -> Printexc.to_string exn 
  end

let test_disconnect_2 () =
  Alcotest.(check string) "Graph" "correct" begin
     try
      let g = ref Null_g and other_g = new_node ('b', 1) in begin
        disconnect g other_g;
        "incorrect" end
    with exn -> "correct" 
  end

let test_disconnect_3 () =
  Alcotest.(check string) "Disconnect" "correct" begin
    try
      let first_head = new_graph ('a', 0) and first_node = new_node ('b', 1)
      and second_head = new_graph ('c', 2) and second_node = new_node ('d', 3) in begin
        connect first_head first_node;
        connect second_head second_node;
        disconnect first_head first_node;
        disconnect second_node second_head;
        if first_head |> getsll |> Your_list.size = 0
          && first_node |> getsll |> Your_list.size = 0
          && second_head |> getsll |> Your_list.size = 0
          && second_node |> getsll |> Your_list.size = 0
        then "correct" else "incorrect" end
    with exn -> Printexc.to_string exn 
  end

let test_disconnect_4 () =
  Alcotest.(check string) "Graph" "correct" begin
     try
      let g = new_graph ('a', 0) and adjacencies = construct_v [
        new_node ('b', 1);
        new_node ('c', 2);
        new_node ('d', 3);
        new_node ('e', 4);
      ] and other_g = new_node ('f', 5) in begin
        Your_list.iter adjacencies (connect g) ;
        disconnect other_g g;
        "incorrect" end
    with exn -> "correct" 
  end

let test_size_1 () =
  Alcotest.(check string) "Graph" "correct" begin
    try
      let g = new_graph ('e', 4) and adjacencies = construct_v [
        new_node ('a', 0);
        new_node ('b', 1);
        new_node ('c', 2);
        new_node ('d', 3);
      ] in Your_list.iter adjacencies (connect g); (*connect g to all adjacencies*)
        if size g = 5 then "correct" else "incorrect"
    with exn -> Printexc.to_string exn 
  end

let test_size_2 () =
  Alcotest.(check int) "Graph" 5 begin
    try
      let g = new_graph ('a', 0) and g1 = new_node ('b', 1)
      and g2 = new_node ('c', 2) and g3 = new_node ('d', 3)
      and g4 = new_node ('e', 4) in begin 
        connect g g1;
        connect g1 g2;
        connect g2 g3; 
        connect g3 g4;
        size g
      end
    with _ -> -1
  end

let test_size_3 () =
  Alcotest.(check string) "adjacencies have degree > 1, branching present" "correct" begin
    try
      let g = new_graph ('a', 0) and g1 = new_node ('b', 1)
      and g2 = new_node ('c', 2) and g3 = new_node ('d', 3)
      and g4 = new_node ('e', 4) and g5 = new_node ('f', 5)
      and g6 = new_node ('g', 6) and g7 = new_node ('h', 7)
      and g8 = new_node ('i', 8) and g9 = new_node ('j', 9)
      and g10 = new_node ('k', 10) in begin 
        (*h=0*)
        connect g g1;
        connect g g2;
        (*h=1*)
        connect g1 g3;
        connect g1 g4;
        connect g2 g5;
        connect g2 g6;
        (*h=2*)
        connect g3 g7;
        connect g3 g8;
        connect g4 g9;
        connect g4 g10;
        if size g = 11 then "correct" else "incorrect"
      end
    with exn -> Printexc.to_string exn; 
  end

let test_size_4 () =
  Alcotest.(check string) "adjacencies have degree > 1, cycles present" "correct" begin
    try
      let g = new_graph ('a', 0) and g1 = new_node ('b', 1)
      and g2 = new_node ('c', 2) and g3 = new_node ('d', 3)
      and g4 = new_node ('e', 4) and g5 = new_node ('f', 5)
      and g6 = new_node ('g', 6) and g7 = new_node ('h', 7)
      and g8 = new_node ('i', 8) and g9 = new_node ('j', 9)
      and g10 = new_node ('k', 10) in begin 
        (*h=0*)
        connect g g1;
        (*the cycle*)
        connect g1 g2;
        connect g2 g3;
        connect g3 g4;
        connect g4 g5;
        connect g5 g6;
        connect g6 g7;
        connect g7 g8;
        connect g8 g9;
        connect g9 g10;
        connect g10 g1;
        Format.printf "size g = %d\n" (size g);
        if size g = 11 then "correct" else "incorrect"
      end
    with exn -> Printexc.to_string exn; 
  end

let test_traverse_to_1 () =
  Alcotest.(check string) "Graph" "correct" begin
    try
      let g = new_graph ('a', 0) and other_g = new_node ('b', 1) in begin
        connect other_g g;
        g := traverse_to g ('b', 1);
        if g |> getpair |> fst = 'b' then "correct" else "incorerect"; end
    with exn -> Printexc.to_string exn 
  end

let test_traverse_to_2 () =
  Alcotest.(check string) "adjacencies have degree > 1, no branching" "correct" begin
    try
      let g = new_graph ('a', 0) and other_g = new_node ('b', 1) in begin
        connect other_g g;
        g := traverse_to g ('b', 1);
        if g |> getpair |> fst = 'b' then "correct" else "incorrect"; end
    with exn -> Printexc.to_string exn
  end

let test_traverse_to_3 () =
  Alcotest.(check string) "adjacencies have degree > 1, branching present" "correct" begin
    try
      let g = new_graph ('a', 0) and g1 = new_node ('b', 1)
      and g2 = new_node ('c', 2) and g3 = new_node ('d', 3)
      and g4 = new_node ('e', 4) and g5 = new_node ('f', 5)
      and g6 = new_node ('g', 6) and g7 = new_node ('h', 7)
      and g8 = new_node ('i', 8) and g9 = new_node ('j', 9)
      and g10 = new_node ('k', 10) in begin 
        (*h=0*)
        connect g g1;
        connect g g2;
        (*h=1*)
        connect g1 g3;
        connect g1 g4;
        connect g2 g5;
        connect g2 g6;
        (*h=2*)
        connect g3 g7;
        connect g3 g8;
        connect g4 g9;
        connect g4 g10;
        (*traverse*)
        g := traverse_to g ('k', 10);
        if g |> getpair |> fst = 'k' then "correct" else "incorrect" end
    with exn -> Printexc.to_string exn; end

let test_traverse_to_4 () =
  Alcotest.(check string) "adjacencies have degree > 1, cycles present" "correct" begin
    try
      let g = new_graph ('a', 0) and g1 = new_node ('b', 1)
      and g2 = new_node ('c', 2) and g3 = new_node ('d', 3)
      and g4 = new_node ('e', 4) and g5 = new_node ('f', 5)
      and g6 = new_node ('g', 6) and g7 = new_node ('h', 7)
      and g8 = new_node ('i', 8) and g9 = new_node ('j', 9)
      and g10 = new_node ('k', 10) in begin
        (*h=0*)
        connect g g1;
        (*the cycle*)
        connect g1 g2;
        connect g2 g3;
        connect g3 g4;
        connect g4 g5;
        connect g5 g6;
        connect g6 g7;
        connect g7 g8;
        connect g8 g9;
        connect g9 g10;
        connect g10 g1;
        if traverse_to g ('f', 5) |> ref |> getpair |> fst = 'f' then "correct" else "incorrect"
      end
    with exn -> Printexc.to_string exn;
  end

let () =
  let open Alcotest in
  run "Graph" [
    "Equality", [
      test_case "equality" `Quick test_eq_1;
      test_case "equality" `Quick test_eq_2;
      test_case "equality" `Quick test_eq_3;
    ];
    "Connect", [
      test_case "Connect to head" `Quick test_connect_1;
      test_case "Connect to null" `Quick test_connect_2;
      test_case "head not in graph" `Quick test_connect_3;
      test_case "Non-empty graph" `Quick test_connect_4;
      test_case "reverse order" `Quick test_connect_5;
      (*test_case "not more than 1 head per graph" `Quick test_connect_6*)
    ];
    "Disconnect", [
      test_case "Disconnect from head" `Quick test_disconnect_1;
      (*test_case "Disconnect from node" `Quick test_disconnect_2;*)
      test_case "empty graph" `Quick test_disconnect_2;
      test_case "reverse order" `Quick test_disconnect_3;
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