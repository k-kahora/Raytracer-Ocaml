let image_width = 256
let image_height = 256

let output_rgb image_width image_height =
  Printf.printf "P3\n%d %d\n255\n" image_width image_height;
  for j = 0 to image_height - 1 do 
    for i = 0 to image_width - 1 do
      let r = (float_of_int i) /. float_of_int (image_width - 1) in
      let g = (float_of_int j) /. float_of_int (image_height - 1) in
      let b = 0.0 in
      let ir = 255.999 *. r |> int_of_float in
      let ig = 255.999 *. g |> int_of_float in
      let ib = 255.999 *. b |> int_of_float in
      Printf.printf "%d %d %d\n" ir ig ib;
    done
  done

let _ = output_rgb image_width image_height

