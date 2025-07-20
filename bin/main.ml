[@@@ocaml.warning "-32-27-26-69"]

open Raylib
open Raylib.Vector
module I = Interval.Interval_f

let material_ground = Hittable.Lambertian {albedo=Color.Color3.init 0.8 0.8 0.}
let mat1 = Hittable.Dielectric {refraction_index=1.5}
let mat2 = Hittable.Lambertian {albedo=Color.Color3.init 0.4 0.2 0.1}
let mat3 = Hittable.Metal {albedo=Color.Color3.init 0.7 0.6 0.5; fuzz=0.}


let ground = Hittable.sphere ~center:(Point3.init 0. (-1000.) 0.) ~radius:1000. ~material:material_ground

let world_list = [
Hittable.sphere ~center:(Point3.init 0. (1.) 0.) ~radius:1.0 ~material:mat1;
Hittable.sphere ~center:(Point3.init (-4.) (1.) 0.) ~radius:1.0 ~material:mat2;
Hittable.sphere ~center:(Point3.init 4. (1.) 0.) ~radius:1.0 ~material:mat3;
ground
]




let camera = Camera.init ~aspect_ratio:(16. /. 9.) ~image_width:400 ~samples_per_pixel:10 ~look_from:(Point3.init 13. 2. 3.) ~lookat:(Point3.init 0. 0. 0.) ~vup:(Vec3.init 0. 1. 0.) ~vfov:20 ~defocus_angle:0.6 ~focus_dist:10. ()

let range a b =
  List.init (b - a) (( + ) a) |> List.map float_of_int

let r_range = range (-11) 11
let sphere_make i j =
  let open Util in
  let center = Point3.init (i +. 0.9 *. (random_float ())) 0.2 (j +. 0.9 *. (random_float ())) in
  match random_float () with
    | a when a < 0.8 ->
       let albedo = Vec3.(Vector.random () *** Vector.random ()) in
       let material = Hittable.Lambertian {albedo} in
       Hittable.sphere ~center ~radius:0.2 ~material
    | a when a < 0.95 ->
       let albedo = Vec3.(Vector.random () *** Vector.random ()) in
       let fuzz = Util.random_float_range 0. 0.5 in
       let material = Hittable.Metal {albedo;fuzz} in
       Hittable.sphere ~center ~radius:0.2 ~material
    | a ->
       let material = Hittable.Dielectric {refraction_index=1.5} in
       Hittable.sphere ~center ~radius:0.2 ~material

let rec world acc r =
  match r with
  | j :: t -> (
    let rec world' acc r =
      match r with
      | i :: t ->
         (
           world' ((sphere_make i j) :: acc) t
         )
      | [] -> acc
    in
    world (world' acc r_range) t
  )
  | [] -> acc
   
let () = Camera.render ~camera ~world:(world world_list r_range) 
