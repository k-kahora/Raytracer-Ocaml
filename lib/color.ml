open Vector

module Color3 = MakeVec3(FloatOps)

let write_color (color : Color3.t) = 
  let r = color.x in
  let g = color.y in
  let b = color.z in
  let r_byte = 255.999 *. r |> int_of_float in
  let g_byte = 255.999 *. g |> int_of_float in
  let b_byte = 255.999 *. b |> int_of_float in
  Printf.printf "%d %d %d\n" r_byte g_byte b_byte

