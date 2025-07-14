[@@@ocaml.warning "-32-27-26"]
open Raylib
open Raylib.Vector
let f = float_of_int
module I = Interval.Interval_f

(* World *)
let world = [
Hittable.sphere ~center:(Point3.init 0. (-100.5) (-1.)) ~radius:100.;
Hittable.sphere ~center:(Point3.init 0. 0. (-1.)) ~radius:0.5;

]

let aspect_ratio = 16.0 /. 9.0
let image_width = 400
let image_height = int_of_float (f image_width /. aspect_ratio)

(* Camera parameters *)
let focal_length = 1.0
let viewport_height = 2.0
let viewport_width = viewport_height *. aspect_ratio
let camera_center = Point3.init 0. 0. 0.

(* Directional vectors: left and up *)
let viewport_u = Vec3.init viewport_width 0. 0.     (* X: left *)
let viewport_v = Vec3.init 0. (-.viewport_height) 0.        (* Y: up *)

(* Per-pixel delta movement in U and V *)
let pixel_delta_u = Vec3.(viewport_u / f image_width)
let pixel_delta_v = Vec3.(viewport_v / f image_height)

(* Upper-left corner of the viewport *)
let viewport_upper_left =
  let open Vec3 in
  camera_center
  - (Vec3.init 0. 0. focal_length)
  - (viewport_u / 2.)
  - (viewport_v / 2.)

(* Pixel (0,0) location: upper-left + half pixel step *)
let pixel00_loc =
  let open Vec3 in
  viewport_upper_left
  + ((pixel_delta_u + pixel_delta_v) * 0.5)


let hit_sphere center radius (ray : Ray.ray)  =  
  let open Vec3 in
  let oc = center - ray.origin in
  let a = dot ray.direction ray.direction in
  let h =  (dot ray.direction oc) in
  let c = (dot oc oc) -. radius *. radius in
  let discriminant = (h *. h) -. ( a *. c) in
  if discriminant < 0. then 
    (-1.)
  else
    (h -. (sqrt discriminant) )/. (a)

let ray_color (ray: Ray.ray) (world: Hittable.h list) =
  let open Color in
  let open Vec3 in
  let sphere_center = Point3.init 0. 0. (-1.) in
  let radius = 0.5 in
  match Hittable.hit_list ~ray:ray ~interval:(I.init 0. Float.infinity) ~hittable_list:world with
    | (Some hit, _, _)-> (hit.normal + (Color3.init 1. 1. 1.)) * 0.5;
| (None,_,_) -> 
    let unit_direction = normalize ray.direction in
    let t = 0.5 *. (unit_direction.y +. 1.0) in
    (Color3.init 1. 1. 1. * (1.0 -. t)) + (Color3.init 0.5 0.7 1.0 * t)

let[@ocaml.warning "-32"] output_rgb image_width image_height =
  Printf.printf "P3\n%d %d\n255\n" image_width image_height;
  for j = 0 to image_height - 1 do 
    for i = 0 to image_width - 1 do
      let open Vec3 in
      let pixel_center = pixel00_loc + ( pixel_delta_u * f i) + (pixel_delta_v * f j) in
      let ray_dir = pixel_center - camera_center in
      let ray = Ray.init camera_center ray_dir in
      let pixel_color = ray_color ray world in
      Color.write_color(pixel_color)
    done
  done

let () = output_rgb image_width image_height
