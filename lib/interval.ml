
module type Comparable = sig
  type t
  val compare : t -> t -> int
end


module type Interval = sig
  type t
  type elem
  val max : t -> elem
  val min : t -> elem
  val contains :  elem -> t -> bool
  val surrounds : elem -> t -> bool
  val init : elem -> elem -> t
  val empty : t 
  val clamp : t -> elem -> elem
end


module MakeInterval (C: Comparable) : (Interval with type elem := C.t) = struct

  type t = Empty | Interval of {min: C.t; max: C.t}

  exception InvalidInterval

  exception EmptyInterval

  let max = function
      | Empty -> raise EmptyInterval
      | Interval {min=_;max} -> max

  let min = function
      | Empty -> raise EmptyInterval
      | Interval {min;_} -> min

  let contains value = function
      | Empty -> raise InvalidInterval
      | Interval {min;max} -> 
        C.compare min value <= 0 && C.compare max value >= 0

  let surrounds value = function
      | Empty -> raise InvalidInterval
      | Interval {min;max} -> 
        C.compare min value <= 0 && C.compare max value >= 0

  let init min max =
    if min > max then raise InvalidInterval else Interval {min;max}

  let empty = Empty

  let clamp interval value = 
    match interval with
    | Empty -> raise EmptyInterval
    | Interval {min;max} -> if value < min then min else if value > max then max else value
end


module Interval_f = MakeInterval(Float)
