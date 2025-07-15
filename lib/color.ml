open Vector

module Color3 = MakeVec3(FloatOps)

let write_color (color : Color3.t) = 
  let open Interval.Interval_f in
  let r = color.x in
  let g = color.y in
  let b = color.z in
  let intenstity = init 0. 0.999 in
  let r_byte = (clamp intenstity r |> ( *. ) 256.) |> int_of_float in
  let g_byte = (clamp intenstity g |> ( *. ) 256.) |> int_of_float in
  let b_byte = (clamp intenstity b |> ( *. ) 256.) |> int_of_float in
  Printf.printf "%d %d %d\n" r_byte g_byte b_byte

