open Ray
open Vector
open Interval
module I = Interval_f
let unit = ()

 
(* private *)
type hit_record = {p: Point3.t; normal: Vec3.t; t: float; mat: material; front_face: bool}
and material = 
| Lambertian of {albedo: Color.Color3.t} 
| Metal of {albedo: Color.Color3.t; fuzz: float}
| Dielectric of {refraction_index: float}

let reflectance cosine refraction_index=
  let r0 = (1. -. refraction_index) /. (1. +. refraction_index) in
  let r0 = r0 *. r0 in
  r0 +. (1. -. r0) *. Stdlib__Float.pow (1. -. cosine) 5.


let[@ocaml.warning "-32-27"] scatter ~hit_record:record ray_in material =
  match material with
  | Lambertian {albedo} -> 
     let open Vector.Vec3 in 
     let scatter_direction = record.normal + Vector.random_unit_vector () in
     let scatter_direction = if Vector.near_zero scatter_direction then record.normal else scatter_direction in
     let scattered = Ray.init record.p scatter_direction in  
     let attenuation = albedo in
     Some (scattered, attenuation)
  | Metal {albedo; fuzz} -> 
     let reflected = Vector.reflect ray_in.direction record.normal |> Vec3.normalize in 
     let reflected = Vec3.( reflected + ( Vector.random_unit_vector(unit) * fuzz) ) in
     let scattered = Ray.init record.p reflected in
     let attenuation = albedo in
     Some (scattered, attenuation)
  | Dielectric {refraction_index} ->
     let attenuation = Color.Color3.init 1.0 1.0 1.0 in
     let ri = if record.front_face then 1. /. refraction_index else refraction_index in
     let unit_direction = Vector.Vec3.normalize ray_in.direction in
     let cos_theta = min Vector.Vec3.(dot ~~unit_direction record.normal ) 1.0 in
     let sin_theta = sqrt(1.0 -. cos_theta*.cos_theta) in
     let cannot_refract = ri *. sin_theta > 1. in
     let direction = if cannot_refract then (* || (reflectance cos_theta ri) > (Util.random_float ()) then *)
       Vector.reflect unit_direction record.normal
     else
       Vector.refract unit_direction record.normal ri
     in
     Some (Ray.init record.p direction, attenuation)


let set_face_normal ~ray:r outward_normal = 
  let open Vec3 in
  let front_face = dot r.direction outward_normal < 0. in
  let normal = if front_face then outward_normal else ~~outward_normal in
  (normal, front_face)
  

(* private *)
type h = Sphere of Vec3.t * float * material
type world = h list

let sphere ~center:c ~radius:r ~material:mat =
    if r < 0. then
      Sphere (c, 0., mat)
    else
      Sphere (c, r, mat)
(* Turn this function into one that return an option not a boolean so Some hit_record or None *)
let hit r ray_t = 
  let open Vec3 in
  function
    Sphere (center,radius,material) -> 
    let oc = center - r.origin in 
    let a = length_squared r.direction in
    let h = dot r.direction oc in
    let c = (length_squared oc) -. (radius *. radius) in
    
    let discriminant = h *. h -. a *. c in
    if (discriminant < 0.) then 
      None
    else
      let sqrtd = sqrt discriminant in
      let root = (h -. sqrtd) /. a in
      if (root <= I.min ray_t|| I.max ray_t <= root ) then 
        let root = (h +. sqrtd) /. a in 
        if (root <= I.min ray_t || I.max ray_t <= root) then
          None
        else
          let t = root in
          let p = Ray.at r t in
          let outward_normal, front_face = ((p - center) / radius ) |> set_face_normal ~ray:r in
          let record = {t;p;normal=outward_normal;mat=material;front_face} in
          Some record
      else 
        let t = root in
        let p = Ray.at r t in
        let outward_normal, front_face = ((p - center) / radius ) |> set_face_normal ~ray:r in
        let record = {t;p;normal=outward_normal;mat=material;front_face} in
        Some record


let hit_list ~ray ~interval ~hittable_list =
   
  List.fold_left (fun (current_record, closest_so_far) obj -> 
      let interval_min = I.min interval in
      match hit ray (I.init interval_min closest_so_far) obj with  
        | None -> (current_record, closest_so_far)
        | Some hit_record -> (Some hit_record, hit_record.t)
) (None, I.max interval) hittable_list
