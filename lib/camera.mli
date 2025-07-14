type t
val render : camera:t -> world:Hittable.world -> unit
val init : ?aspect_ratio:float -> ?image_width:int -> unit -> t

