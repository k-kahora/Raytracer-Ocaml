
open Vector
type ray = {origin: Vec3.t; direction: Vec3.t }
let init origin direction =  
  {origin; direction}
open Vec3
let at ray t = 
  ray.origin ^+ ray.direction ^* t


 
