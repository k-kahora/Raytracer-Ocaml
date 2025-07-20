open Raylib
open Raylib.Vector
module I = Interval.Interval_f

(* let material_left = Hittable.Lambertian {albedo=Color.Color3.init 0. 0. 1.} *)
(* let material_right = Hittable.Lambertian {albedo=Color.Color3.init 1. 0. 0.} *)
let material_ground = Hittable.Lambertian {albedo=Color.Color3.init 0.8 0.8 0.}
let material_center = Hittable.Lambertian {albedo=Color.Color3.init 0.1 0.2 0.5}
let material_left = Hittable.Dielectric {refraction_index=1.5}
let material_bubble = Hittable.Dielectric {refraction_index=1.0 /. 1.5}
let material_right = Hittable.Metal {albedo=Color.Color3.init 0.8 0.6 0.2; fuzz=1.0}

(* let r = Float.pi /. 4. |> cos *)
(* let world = [ *)
    (* Hittable.sphere ~center:(Point3.init (-.r) 0. (-1.)) ~radius:r ~material:material_left; *)
    (* Hittable.sphere ~center:(Point3.init r 0. (-1.)) ~radius:r ~material:material_right *)

(* ] *)


let world = [
Hittable.sphere ~center:(Point3.init 0. (-100.5) (-1.)) ~radius:100. ~material:material_ground ;
Hittable.sphere ~center:(Point3.init 0. 0. (-1.2)) ~radius:0.5 ~material:material_center;
Hittable.sphere ~center:(Point3.init (-1.) 0. (-1.)) ~radius:0.4 ~material:material_bubble;
Hittable.sphere ~center:(Point3.init (-1.) 0. (-1.)) ~radius:0.5 ~material:material_left;
Hittable.sphere ~center:(Point3.init 1. 0. (-1.)) ~radius:0.5 ~material:material_right;
]

let camera = Camera.init ~aspect_ratio:(16. /. 9.) ~image_width:400 ~samples_per_pixel:100 ~look_from:(Point3.init (-2.) 2. 1.) ~lookat:(Point3.init 0. 0. (-1.)) ~vup:(Vec3.init 0. 1. 0.) ~vfov:20 ~defocus_angle:10. ~focus_dist:3.4 ()
let () = Camera.render ~camera ~world
