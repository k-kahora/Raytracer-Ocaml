type t
val render : camera:t -> world:Hittable.world -> unit
val init : ?aspect_ratio:float -> ?image_width:int -> ?samples_per_pixel:int -> ?max_depth:int -> ?vfov:int -> ?look_from:Vector.Point3.t -> ?lookat:Vector.Point3.t -> ?vup:Vector.Vec3.t -> ?defocus_angle:float -> ?focus_dist:float -> unit -> t

