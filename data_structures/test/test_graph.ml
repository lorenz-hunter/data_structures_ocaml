open List
open Graph

let test_connect_1 () =
  Alcotest.(check bool) "Graph" true begin
    try
      let g = new_graph ('a', 0) and other_g = new_node ('b', 1) in
        g := connect g other_g;
        if exists (V !other_g) (g |> getlist) then true else false
    with _ -> false
  end

let () =
  let open Alcotest in
  run "Graph" [
    "Connect", [
      test_case "Add to empty graph" `Quick test_connect_1;
    ];
  ]