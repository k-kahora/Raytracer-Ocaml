module type NUM = sig
  type t
  val zero : t
  val add : t -> t -> t
  val sub : t -> t -> t
  val mul : t -> t -> t
  val div : t -> t -> t
  val equal : t -> t -> bool
  val sqrt : t -> t 
  val to_string : t -> string 
  val negate : t -> t
end

module FloatOps = struct
  type t = float
  let zero = 0.0
  let mul = ( *. )
  let add = ( +. )
  let sub = ( -. )
  let div = ( /. )
  let sqrt = Float.sqrt 
  let equal_eps ~eps a b = 
    Float.abs(a -. b) < eps 
  let equal a b = equal_eps a b ~eps:0.0001
  let to_string a = Printf.sprintf "%.4f" a
  let negate a = (-1.) *. a 
end

module MakeVec3 (N: NUM) = struct
  type t = {x: N.t; y: N.t; z: N.t}
  let zero = {x=N.zero; y= N.zero; z= N.zero}
  let sub v u = {x = N.sub v.x u.x; y = N.sub v.y u.y; z = N.sub v.z u.z}
  let ( - ) = sub
  let add v u = {x = N.add v.x u.x; y = N.add v.y u.y; z = N.add v.z u.z}
  let ( + ) = add
  let multipy v s = {x = N.mul v.x s.x; y = N.mul v.y s.y; z = N.mul v.z s.z}
  let ( *** ) = multipy
  let mul v s = {x = N.mul v.x s; y = N.mul v.y s; z = N.mul v.z s}
  let ( * ) = mul
  let div v s = {x = N.div v.x s; y = N.div v.y s; z = N.div v.z s}
  let ( / ) = div
  let init x y z = {x;y;z} 
  let to_string v = Printf.sprintf "<%s, %s, %s>" (N.to_string v.x) (N.to_string v.y) (N.to_string v.z) 
  let length_squared v = [N.mul v.x v.x; N.mul v.y v.y; N.mul v.z v.z] |> List.fold_left ( N.add ) N.zero
  let length v = N.sqrt @@ length_squared v
  let negate v = 
    {x=N.negate v.x; y=N.negate v.y; z=N.negate v.z}
  let ( ~~ ) = negate
  let dot v u = 
    let x = N.mul v.x u.x in
    let y = N.mul v.y u.y in
    let z = N.mul v.z u.z in
    List.fold_left N.add N.zero [x;y;z] 
  let cross u v = 
    let x = N.sub (N.mul u.y v.z) (N.mul u.z v.y) in
    let y = N.sub (N.mul u.z v.x) (N.mul u.x v.z) in
    let z = N.sub (N.mul u.x v.y) (N.mul u.y v.x) in
    {x;y;z}
  let normalize v = v / (length v) 
  let equal u v = 
    N.equal u.x v.x && N.equal u.y v.y && N.equal u.z v.z

  let pp fmt v = Format.fprintf fmt "%s" (to_string v)
    
  let alc_vector = Alcotest.testable pp equal
end

module Vec3 = MakeVec3(FloatOps)

let random () = 
  let open Util in
  let random () = 
    random_float ()
  in
  Vec3.init (random ()) (random ()) (random ())
let random_range min max =
  let open Util in
  let random () = random_float_range min max in
  Vec3.init (random ()) (random ()) (random ())

let rec random_unit_vector () = 
  let open Vec3 in
  let p = random_range (-1.) 1. in
  let lensq = length_squared p in
  if lensq <= 1. && lensq >= 1e-20 then
    p / sqrt(lensq)
  else
    random_unit_vector ()

let random_on_hemisphere normal = 
  let on_unit_sphere = random_unit_vector () in
  let open Vec3 in
  if dot on_unit_sphere normal > 0. then
    on_unit_sphere
  else
    on_unit_sphere * (-1.)

let near_zero vector = 
  let open Vec3 in
  let s = 1e-8 in
  vector.x < s && vector.y < s && vector.z < s

let reflect vector normal = 
  Vec3.(vector - normal * (2. *. dot vector normal ))

(* snells law *)
let refract uv n etai_over_etat = 
  let cos_theta = min Vec3.(dot ~~uv n) 1.0 in
  let r_out_perp = Vec3.((uv + n*cos_theta) * etai_over_etat)in
  let r_out_para =  Vec3.(n *( (-1.) *. sqrt( Float.abs 1.0 -. length_squared(r_out_perp)))) in
  Vec3.(r_out_perp + r_out_para)

module Point3 = MakeVec3(FloatOps)

let rec random_in_unit_disk () = 
  let p = Vec3.init (Util.random_float_range (-1.) 1. ) (Util.random_float_range (-1.) 1.) 0. in
  if Vec3.length_squared p < 1. then
    p
  else
    random_in_unit_disk ()

