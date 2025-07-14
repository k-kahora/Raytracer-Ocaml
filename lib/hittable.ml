open Ray
open Vector
open Interval
module I = Interval_f
 
(* private *)
type hit_record = {p: Point3.t; normal: Vec3.t; t: float}
let blank_record = {p=Point3.init 0. 0. 0.; normal=Vec3.init 0. 0. 0.; t=0.}

let set_face_normal ~ray:r outward_normal = 
  let open Vec3 in
  let front_face = dot r.direction outward_normal < 0. in
  let normal = if front_face then outward_normal else outward_normal * -1. in
  normal

(* private *)
type h = Sphere of Vec3.t * float

let sphere ~center:c ~radius:r =
    if r < 0. then
      Sphere (c, 0.)
    else
      Sphere (c, r)
(* Turn this function into one that return an option not a boolean so Some hit_record or None *)
let hit r ray_t = 
  let open Vec3 in
  function
    Sphere (center,radius) -> 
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
          let outward_normal = ((p - center) / radius ) |> set_face_normal ~ray:r in
          let record = {t;p;normal=outward_normal} in
          Some record
      else 
        let t = root in
        let p = Ray.at r t in
        let outward_normal = ((p - center) / radius ) |> set_face_normal ~ray:r in
        let record = {t;p;normal=outward_normal} in
        Some record


let hit_list ~ray ~interval ~hittable_list =
   
  List.fold_left (fun (current_record, closest_so_far, interval) obj -> 
      let interval = I.init (I.min interval) closest_so_far in
      match hit ray interval obj with  
        | None -> (current_record, closest_so_far, interval)
        | Some hit_record -> (Some hit_record, hit_record.t, interval)
) (None, I.max interval, interval) hittable_list
