(* module type Mat = sig *)
(*   val scater : Ray.ray -> Hittable.hit_record -> Color.Color3.t -> Ray.ray -> bool *)
(* end *)

open Hittable
type m = Lambertian of {albedo: Color.Color3.t}
let mat mat_type albedo =
  match mat_type with
    | `Lambertian -> Lambertian {albedo}
        | _ -> failwith "invalid variant"

let[@ocaml.warning "-32-27"] scatter ~hit_record:record ray_in material =
  match material with
    | Lambertian {albedo} -> 
       let open Vector.Vec3 in 
       let scatter_direction = record.normal + Vector.random_unit_vector () in
       let scattered = Ray.init record.p scatter_direction in  
       let attenuation = albedo in
       Some (scattered, attenuation)

       


