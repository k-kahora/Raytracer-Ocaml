let degrees_to_radians degrees = degrees *. (Float.pi /. 180.0)

let random_float () = 
  Random.float 1.
let random_float_range min max =
  min +. ( ( random_float () ) *. (max -. min) )

