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

let camera = Camera.init ~aspect_ratio:(16. /. 9.) ~image_width:400 ()
let () = Camera.render ~camera ~world
