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

let () =
  let open Alcotest in
  run "Graph" [
    "Connect", [
      test_case "Add to empty graph" `Quick test_connect_1;
      test_case "Add to non-empty graph" `Quick test_connect_2;
    ];
    "Disconnect", [
      test_case "Subtract from non-empty graph" `Quick test_disconnect_1;
    ];
  ]