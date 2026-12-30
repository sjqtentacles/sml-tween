signature TWEEN =
sig
  datatype easing
    = Linear
    | QuadIn | QuadOut | QuadInOut
    | CubicIn | CubicOut | CubicInOut
    | QuartIn | QuartOut | QuartInOut
    | QuintIn | QuintOut | QuintInOut
    | SineIn | SineOut | SineInOut
    | ExpoIn | ExpoOut | ExpoInOut
    | CircIn | CircOut | CircInOut
    | BackIn | BackOut | BackInOut
    | ElasticIn | ElasticOut | ElasticInOut
    | BounceIn | BounceOut | BounceInOut

  (* ease e t : maps [0,1] -> roughly [0,1]; back/elastic/bounce overshoot.
     Outside [0,1] the formulas extrapolate, except that the Circ curves hold
     the value they have where their circle ends. *)
  val ease : easing -> real -> real

  (* lerp start stop t = start + (stop - start) * t *)
  val lerp : real -> real -> real -> real

  (* tween e a b t = lerp a b (ease e t) *)
  val tween : easing -> real -> real -> real -> real

  type 'a frame = { at : real, easing : easing, value : 'a }

  (* sample lerpFn frames time : interpolate over a keyframe timeline.
     At a time shared by several frames, the last of them in the list wins. *)
  val sample : ('a -> 'a -> real -> 'a) -> 'a frame list -> real -> 'a
end
