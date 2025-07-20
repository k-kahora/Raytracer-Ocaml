[@@@ocaml.warning "-32-27-26-69"]

module I = Interval.Interval_f

let rec ray_color (ray: Ray.ray) (world: Hittable.h list) ~depth =
  let open Color in
  match Hittable.hit_list ~ray:ray ~interval:(I.init 1e-3 Float.infinity) ~hittable_list:world with
  | Some hit, _ when depth > 0 ->
     let new_depth = depth - 1 in
     (* let direction = Vector.random_on_hemisphere hit.normal in *)
     (* True lambertian reflection *)
     let direction = Vector.Vec3.(hit.normal + Vector.random_unit_vector () )in
     let open Vector.Vec3 in
     let white = Color.Color3.init 0. 0. 0. in
     (match Hittable.scatter ~hit_record:hit ray hit.mat with
     | Some (scattered, color) -> 
        ( ray_color scattered world ~depth:new_depth ) *** color
     | None -> white)
  | None, _ | _ ->
        let open Vector.Vec3 in
        let unit_direction = normalize ray.direction in
        let t = 0.5 *. (unit_direction.y +. 1.0) in
        (Color3.init 1. 1. 1. * (1.0 -. t)) + (Color3.init 0.5 0.7 1.0 * t)

let f = float_of_int


type t = {
    aspect_ratio: float;
    image_width: int;
    image_height: int;
    pixel_samples_scale: float;
    samples_per_pixel: int;
    center: Vector.Point3.t;
    pixel_delta_u: Vector.Vec3.t;
    pixel_delta_v: Vector.Vec3.t;
    defocus_disk_u: Vector.Vec3.t;
    defocus_disk_v: Vector.Vec3.t;
    defocus_angle: float;
    pixel00_loc: Vector.Point3.t;
}

let sample_square () = 
  let open Util in
  Vector.Vec3.init (random_float () -. 0.5) (random_float () -. 0.5) 0.

let defocus_disk_sample cam = 
  let p = Vector.random_in_unit_disk () in
  let open Vector.Vec3 in
  cam.center + (cam.defocus_disk_u * p.x) + (cam.defocus_disk_v * p.y)
  
let get_ray cam i j =
  let i,j = f i, f j in
  let offset = sample_square () in
  let open Vector.Vec3 in
  let pixel_sample = cam.pixel00_loc + (cam.pixel_delta_u * (i +. offset.x)) + (cam.pixel_delta_v * (j +. offset.y)) in
  let ray_origin = if cam.defocus_angle <= 0. then cam.center else defocus_disk_sample cam in
  let ray_dir = pixel_sample - ray_origin in
  let ray = Ray.init ray_origin ray_dir in
  ray

let render ~camera:cam ~world =
  Printf.printf "P3\n%d %d\n255\n" cam.image_width cam.image_height;
  let image_height, image_width = cam.image_height - 1, cam.image_width - 1 in
  let open Vector.Vec3 in
  for j = 0 to image_height do 
    for i = 0 to image_width do
      let pixel_color = ref (Color.Color3.init 0. 0. 0.) in
      for _ = 0 to cam.samples_per_pixel do
        let r = get_ray cam i j in
        pixel_color := (ray_color r world ~depth:50) + !pixel_color ;
      done;
      Color.write_color (!pixel_color * cam.pixel_samples_scale)
    done;
  done


let init ?(aspect_ratio=1.0) ?(image_width=100) ?(samples_per_pixel=10) ?(max_depth=500) ?(vfov=90) ?(look_from=Vector.Point3.init 0. 0. 0.) ?(lookat=Vector.Point3.init 0. 0. (-1.)) ?(vup=Vector.Vec3.init 0. 1. 0.) ?(defocus_angle=0.) ?(focus_dist=10.) () = 
    let open Vector in
    let image_height = (f image_width /. aspect_ratio) |> int_of_float in
    let pixel_samples_scale = 1. /. (f samples_per_pixel) in

    (* Camera parameters *)
    let center = look_from in

    let theta = vfov |> float_of_int |> Util.degrees_to_radians in
    let h = tan(theta /. 2.) in
    let viewport_height = 2.0 *. h *. focus_dist in
    let viewport_width = viewport_height *. aspect_ratio in
    let w,u,v = begin
      let open Vec3 in
      let w = look_from - lookat |> normalize in 
      let u = cross vup w |> normalize in
      let v = cross w u in
      (w,u,v)
    end
    in
    (* Directional vectors: left and up *)
    let viewport_u = Vec3.(u * viewport_width) in
    let viewport_v = Vec3.(~~v * viewport_height) in

    (* Per-pixel delta movement in U and V *)
    let pixel_delta_u = Vec3.(viewport_u / f image_width) in
    let pixel_delta_v = Vec3.(viewport_v / f image_height) in

    (* Upper-left corner of the viewport *)
    let viewport_upper_left =
    let open Vec3 in
    center
    - (w * focus_dist)
    - (viewport_u / 2.)
    - (viewport_v / 2.)
    in

    (* Pixel (0,0) location: upper-left + half pixel step *)
    let pixel00_loc =
    let open Vec3 in
    viewport_upper_left
    + ((pixel_delta_u + pixel_delta_v) * 0.5)
    in
    let defocus_radius = defocus_angle /. 2. |> Util.degrees_to_radians |> tan |> Float.mul focus_dist in
    let defocus_disk_u = Vec3.(u * defocus_radius) in
    let defocus_disk_v = Vec3.(v * defocus_radius) in
    {aspect_ratio; image_width; image_height; samples_per_pixel; pixel_samples_scale; center; pixel_delta_u; pixel_delta_v; pixel00_loc; defocus_disk_u; defocus_disk_v; defocus_angle}

