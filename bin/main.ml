[@@@ocaml.warning "-32"]
open Raylib
open Raylib.Vector
open Raylib.Vector.Vec3

let f = float_of_int

let aspect_ratio = 16.0 /. 9.0

let image_width = 400
let image_height =  int_of_float @@ float_of_int(image_width) /. aspect_ratio

let focal_length = 1.0
let viewport_height = 2.0
let viewport_width = viewport_height *. aspect_ratio
let camera_center = Point3.init 0. 0. 0.

let viewport_u = Vec3.init viewport_width 0. 0.
let viewport_v = Vec3.init 0. (-1. *. viewport_height) 0.

let pixel_delta_u = viewport_u ^/ f image_width
let pixel_delta_v = viewport_v ^/ f image_height

let viewport_upper_left = camera_center ^- (Vec3.init 0. 0. focal_length) ^- (viewport_u ^/ f 2) ^- (viewport_v ^/ f 2)  
let pixel00_loc = viewport_upper_left ^+ ((pixel_delta_u ^+ pixel_delta_v) ^* 0.5)

let _print_vector v = Vec3.to_string v |> print_endline 


let[@ocaml.warning "-32"] output_rgb image_width image_height =
  Printf.printf "P3\n%d %d\n255\n" image_width image_height;
  for j = 0 to image_height - 1 do 
    for i = 0 to image_width - 1 do
      let pixel_center = pixel00_loc ^+ ( pixel_delta_u ^* f i) ^+ (fj ^* pixel_delta_v)
      let ray_dir = pixel_center - camera_center
      let r = (float_of_int i) /. float_of_int (image_width - 1) in
      let g = (float_of_int j) /. float_of_int (image_height - 1) in
      let b = 0.0 in
      let pixel_color = ray_color()
      Color.write_color(Color.Color3.(init r g b) )
    done
  done

(* let () = output_rgb image_width image_height *)
