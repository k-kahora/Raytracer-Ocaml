type t
val render : camera:t -> world:Hittable.world -> unit
val init : ?aspect_ratio:float -> ?image_width:int -> ?samples_per_pixel:int -> ?max_depth:int -> ?vfov:int -> unit -> t

