
open Raylib.Vector.Vec3

let test_subtraction () = 
  let a = init 0. 0. 0. in
  let b = init 0. 0. 1. in
  let c = init 1.755 0. 0. in
  let d = init 0. (-1.) 0. in
  let sub_result =  (((a ^- b) ^- c) ^- d) in
  Alcotest.(check alc_vector) "same vectors" sub_result (init 0. 0. 0.)

let test_addition () = 
  let a = init 1. 3. 4. in
  let b = init 1. 3. 4. in
  let add_result = a ^+ b  in
  Alcotest.(check alc_vector) "same vectors" add_result (init 2. 6. 8.) 

let () =
  let open Alcotest in
  run "Vector tests"
    [  "addition and subtraction" , 
[test_case "Additon" `Quick test_addition; 
 test_case "Subtraction" `Quick test_subtraction ]  ]
