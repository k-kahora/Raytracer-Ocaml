open Vector
let _image_width = 256
let _image_height = 256

module Vec3 = MakeVec3(FloatOps)
open Vec3

let print_vector v = Vec3.to_string v |> print_endline 


let _output_rgb image_width image_height =
  Printf.printf "P3\n%d %d\n255\n" image_width image_height;
  for j = 0 to image_height - 1 do 
    for i = 0 to image_width - 1 do
      let r = (float_of_int i) /. float_of_int (image_width - 1) in
      let g = (float_of_int j) /. float_of_int (image_height - 1) in
      let b = 0.0 in
      let ir = 255.999 *. r |> int_of_float in
      let ig = 255.999 *. g |> int_of_float in
      let ib = 255.999 *. b |> int_of_float in
      Printf.printf "%d %d %d\n" ir ig ib;
    done
  done

(* let _ = output_rgb image_width image_height *)
let x = Vec3.init 3. 5. 6.
let u = Vec3.init 3. 7. 8.
let x_2 = x ^* 2.
let _x = Vec3.(add x u |> to_string |> print_endline)
let _x =  x ^* 2. |> Vec3.to_string |> print_endline
let _x =  x_2 ^/ 2. |> Vec3.to_string |> print_endline
let _ = Vec3.length x_2  |> print_float
let _ = Vec3.cross x_2 u |> print_vector
let _ = Vec3.cross x_2 u |> Vec3.normalize |> print_vector
let _ = Vec3.cross x_2 u |> Vec3.normalize |> Vec3.length |> print_float
 
