module type NUM = sig
  type t
  val zero : t
  val add : t -> t -> t
  val mul : t -> t -> t
  val to_string : t -> string 
end

module FloatOps = struct
  type t = float
  let zero = 0.0
  let mul = ( *. )
  let add = ( +. )
  let to_string a = Printf.sprintf "%.1f" a
end

module IntOps = struct
  type t = int
  let zero = 0
  let mul = ( * )
  let add = ( + )
  let to_string = string_of_int
end

module MakeVec3 (N: NUM) = struct
  type t = {x: N.t; y: N.t; z: N.t}
  let zero = {x=N.zero; y= N.zero; z= N.zero}
  let add v u = {x = N.add v.x u.x; y = N.add v.y u.y; z = N.add v.z u.z}
  let mul v s = {x = N.mul v.x s; y = N.mul v.y s; z = N.mul v.z s}
  let ( ^* ) = mul
  let init x y z = {x;y;z} 
  let to_string v = Printf.sprintf "<%s, %s, %s>" (N.to_string v.x) (N.to_string v.y) (N.to_string v.z) 
end



