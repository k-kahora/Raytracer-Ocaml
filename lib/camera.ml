[@@@ocaml.warning "-32-27-26-69"]
module I = Interval.Interval_f
let f = float_of_int

let ray_color (ray: Ray.ray) (world: Hittable.h list) =
  let open Color in
  let open Vector.Vec3 in
  match Hittable.hit_list ~ray:ray ~interval:(I.init 0. Float.infinity) ~hittable_list:world with
    | Some hit, _ ->
       (hit.normal + (Color3.init 1. 1. 1.)) * 0.5;
    | None,_ ->
        let unit_direction = normalize ray.direction in
        let t = 0.5 *. (unit_direction.y +. 1.0) in
        (Color3.init 1. 1. 1. * (1.0 -. t)) + (Color3.init 0.5 0.7 1.0 * t)

type t = {
    aspect_ratio: float;
    image_width: int;
    image_height: int;
    center: Vector.Point3.t;
    pixel_delta_u: Vector.Vec3.t;
    pixel_delta_v: Vector.Vec3.t;
    pixel00_loc: Vector.Point3.t;
}

let render ~camera:cam ~world =
  Printf.printf "P3\n%d %d\n255\n" cam.image_width cam.image_height;
  for j = 0 to cam.image_height - 1 do 
    for i = 0 to cam.image_width - 1 do
      let open Vector.Vec3 in
      let pixel_center = cam.pixel00_loc + ( cam.pixel_delta_u * f i) + (cam.pixel_delta_v * f j) in
      let ray_dir = pixel_center - cam.center in
      let ray = Ray.init cam.center ray_dir in
      let pixel_color = ray_color ray world in
      Color.write_color pixel_color
    done
  done

let init ?(aspect_ratio=1.0) ?(image_width=100) () = 
    let open Vector in
    (* let aspect_ratio = 16.0 /. 9.0 *)
    (* let image_width = 400 *)
    let image_height = int_of_float (f image_width /. aspect_ratio) in

    (* Camera parameters *)
    let focal_length = 1.0 in
    let viewport_height = 2.0 in
    let viewport_width = viewport_height *. aspect_ratio in
    let center = Point3.init 0. 0. 0. in

    (* Directional vectors: left and up *)
    let viewport_u = Vec3.init viewport_width 0. 0. in    (* X: left *) 
    let viewport_v = Vec3.init 0. (-.viewport_height) 0. in        (* Y: up *)

    (* Per-pixel delta movement in U and V *)
    let pixel_delta_u = Vec3.(viewport_u / f image_width) in
    let pixel_delta_v = Vec3.(viewport_v / f image_height) in

    (* Upper-left corner of the viewport *)
    let viewport_upper_left =
    let open Vec3 in
    center
    - (Vec3.init 0. 0. focal_length)
    - (viewport_u / 2.)
    - (viewport_v / 2.)
    in

    (* Pixel (0,0) location: upper-left + half pixel step *)
    let pixel00_loc =
    let open Vec3 in
    viewport_upper_left
    + ((pixel_delta_u + pixel_delta_v) * 0.5)
    in
    {aspect_ratio; image_width; image_height; center; pixel_delta_u; pixel_delta_v; pixel00_loc}
    

