structure Tests =
struct
  open Tween

  (* Forced-decimal formatter: deterministic across MLton and Poly/ML
     (always a decimal point, leading "-" not "~", fixed 6 dp). *)
  fun fmtReal r =
    let val s = if Real.signBit r then "-" else ""
        val a = Real.abs r
        val scaled = Real.realRound (a * 1000000.0)
        val whole = Real.floor (scaled / 1000000.0)
        val frac  = Real.floor scaled - whole * 1000000
    in s ^ Int.toString whole ^ "." ^ StringCvt.padLeft #"0" 6 (Int.toString frac) end

  (* Harness lacks real checks; epsilon comparison helper. *)
  fun checkReal name (expected, actual) =
    if Real.abs (expected - actual) < 1E~6
    then Harness.check name true
    else Harness.check (name ^ " (" ^ fmtReal expected ^ " <> " ^ fmtReal actual ^ ")") false

  fun checkRealEps eps name (expected, actual) =
    if Real.abs (expected - actual) < eps
    then Harness.check name true
    else Harness.check (name ^ " (" ^ fmtReal expected ^ " <> " ^ fmtReal actual ^ ")") false

  val allEasings =
    [ ("Linear", Linear)
    , ("QuadIn", QuadIn), ("QuadOut", QuadOut), ("QuadInOut", QuadInOut)
    , ("CubicIn", CubicIn), ("CubicOut", CubicOut), ("CubicInOut", CubicInOut)
    , ("QuartIn", QuartIn), ("QuartOut", QuartOut), ("QuartInOut", QuartInOut)
    , ("QuintIn", QuintIn), ("QuintOut", QuintOut), ("QuintInOut", QuintInOut)
    , ("SineIn", SineIn), ("SineOut", SineOut), ("SineInOut", SineInOut)
    , ("ExpoIn", ExpoIn), ("ExpoOut", ExpoOut), ("ExpoInOut", ExpoInOut)
    , ("CircIn", CircIn), ("CircOut", CircOut), ("CircInOut", CircInOut)
    , ("BackIn", BackIn), ("BackOut", BackOut), ("BackInOut", BackInOut)
    , ("ElasticIn", ElasticIn), ("ElasticOut", ElasticOut), ("ElasticInOut", ElasticInOut)
    , ("BounceIn", BounceIn), ("BounceOut", BounceOut), ("BounceInOut", BounceInOut)
    ]

  (* sampled t-values 0.0, 0.1, ..., 1.0 *)
  val ts = List.tabulate (11, fn i => real i / 10.0)

  fun nonDecreasing f =
    let
      val vals = List.map f ts
      fun go (a :: (rest as b :: _)) = a <= b + 1E~9 andalso go rest
        | go _ = true
    in go vals end

  fun section1_linear () =
    let in
      Harness.section "Linear easing";
      checkReal "ease Linear 0.0 = 0.0" (0.0, ease Linear 0.0);
      checkReal "ease Linear 1.0 = 1.0" (1.0, ease Linear 1.0);
      checkReal "ease Linear 0.5 = 0.5" (0.5, ease Linear 0.5)
    end

  fun section2_boundaries () =
    let in
      Harness.section "Boundary contract for all 30 easings";
      List.app (fn (nm, e) =>
        (checkRealEps 1E~6 ("ease " ^ nm ^ " 0.0 ~= 0.0") (0.0, ease e 0.0);
         checkRealEps 1E~6 ("ease " ^ nm ^ " 1.0 ~= 1.0") (1.0, ease e 1.0)))
        allEasings
    end

  fun section3_monotonicity () =
    let in
      Harness.section "Monotonicity";
      Harness.check "QuadIn non-decreasing" (nonDecreasing (ease QuadIn));
      Harness.check "QuadOut non-decreasing" (nonDecreasing (ease QuadOut));
      Harness.check "CubicIn non-decreasing" (nonDecreasing (ease CubicIn));
      Harness.check "CubicOut non-decreasing" (nonDecreasing (ease CubicOut))
    end

  fun section4_tweenlerp () =
    let in
      Harness.section "tween and lerp";
      checkReal "lerp 0.0 10.0 0.5 = 5.0" (5.0, lerp 0.0 10.0 0.5);
      checkReal "lerp 2.0 4.0 0.0 = 2.0" (2.0, lerp 2.0 4.0 0.0);
      checkReal "lerp 2.0 4.0 1.0 = 4.0" (4.0, lerp 2.0 4.0 1.0);
      checkReal "tween Linear 0.0 10.0 0.5 = 5.0" (5.0, tween Linear 0.0 10.0 0.5);
      checkReal "tween QuadIn 0.0 10.0 0.5 = 2.5" (2.5, tween QuadIn 0.0 10.0 0.5)
    end

  fun section5_knownvalues () =
    let in
      Harness.section "Known easing values";
      checkRealEps 1E~3 "ease QuadIn 0.5 ~= 0.25" (0.25, ease QuadIn 0.5);
      checkRealEps 1E~3 "ease QuadOut 0.5 ~= 0.75" (0.75, ease QuadOut 0.5);
      checkRealEps 1E~3 "ease SineIn 0.5 ~= 0.2929" (0.2929, ease SineIn 0.5)
    end

  fun section6_sample () =
    let
      val realLerp = fn a => fn b => fn t => a + (b - a) * t
      val frames =
        [ { at = 0.0, easing = Linear, value = 0.0 }
        , { at = 1.0, easing = Linear, value = 10.0 }
        , { at = 2.0, easing = Linear, value = 20.0 }
        ]
      fun s t = sample realLerp frames t
    in
      Harness.section "sample over keyframe timeline";
      checkReal "sample t=0.0 = 0.0" (0.0, s 0.0);
      checkReal "sample t=0.5 ~= 5.0" (5.0, s 0.5);
      checkReal "sample t=1.0 = 10.0" (10.0, s 1.0);
      checkReal "sample t=2.0 = 20.0" (20.0, s 2.0);
      checkReal "sample t<0 = first value (0.0)" (0.0, s (~1.0));
      checkReal "sample t>2 = last value (20.0)" (20.0, s 3.0)
    end

  fun section7_bounds () =
    let
      (* finer sample set including overshoot regions *)
      val fine = List.tabulate (101, fn i => real i / 100.0)
      fun within e =
        List.all (fn t => let val v = ease e t in v >= ~0.3 andalso v <= 1.3 end) fine
    in
      Harness.section "Bounce/elastic stay within [-0.3, 1.3]";
      Harness.check "ElasticIn in [-0.3,1.3]" (within ElasticIn);
      Harness.check "ElasticOut in [-0.3,1.3]" (within ElasticOut);
      Harness.check "ElasticInOut in [-0.3,1.3]" (within ElasticInOut);
      Harness.check "BounceIn in [-0.3,1.3]" (within BounceIn);
      Harness.check "BounceOut in [-0.3,1.3]" (within BounceOut);
      Harness.check "BounceInOut in [-0.3,1.3]" (within BounceInOut)
    end

  fun section8_continuity () =
    let
      (* the largest move between samples 1E~5 apart; the Expo curves step by
         2^-10 onto their endpoint, every other curve is continuous *)
      fun smooth e =
        let
          fun go (i, prev) =
            i > 100000 orelse
            let val v = ease e (real i / 100000.0)
            in Real.abs (v - prev) < 0.01 andalso go (i + 1, v) end
        in go (1, ease e 0.0) end
    in
      Harness.section "No jumps between nearby samples";
      List.app (fn (nm, e) => Harness.check (nm ^ " is continuous") (smooth e)) allEasings;
      checkReal "ElasticOut leaves 0 continuously" (0.0, ease ElasticOut 1E~9);
      checkReal "ElasticIn reaches 1 continuously" (1.0, ease ElasticIn 0.999999999);
      checkReal "ElasticInOut 0.5 = 0.5" (0.5, ease ElasticInOut 0.5);
      checkReal "ElasticInOut just below 0.5" (0.5, ease ElasticInOut 0.499999999);
      (* past the first quarter period the damped amplitude is 0.75: where the
         sine is 1 the curve is off its target by 0.75 * 2^(-10t) *)
      checkReal "ElasticOut 0.15" (1.0 + 0.75 * Math.pow (2.0, ~1.5), ease ElasticOut 0.15);
      checkReal "ElasticIn 0.85" (~0.75 * Math.pow (2.0, ~1.5), ease ElasticIn 0.85);
      checkReal "ElasticInOut 0.6125" (1.0 + 0.375 * Math.pow (2.0, ~2.25), ease ElasticInOut 0.6125);
      Harness.check "ElasticOut rises steadily to its target"
        (List.all (fn i => ease ElasticOut (real i / 1000.0) < ease ElasticOut (real (i + 1) / 1000.0))
           (List.tabulate (75, fn i => i)))
    end

  fun section9_outside () =
    let
      (* sixty steps of 1/60 end just above 1 *)
      val overshot = List.foldl (fn (_, a) => a + 1.0 / 60.0) 0.0 (List.tabulate (60, fn i => i))
      fun isNumber e = List.all (fn t => not (Real.isNan (ease e t)))
                         [~1.0, ~0.25, ~1E~9, overshot, 1.25, 2.5]
    in
      Harness.section "t outside [0,1]";
      List.app (fn (nm, e) => Harness.check (nm ^ " is never NaN") (isNumber e)) allEasings;
      checkReal "CircIn just above 1" (1.0, ease CircIn overshot);
      checkReal "CircOut just below 0" (0.0, ease CircOut ~1E~9);
      checkReal "CircInOut far below 0" (0.5, ease CircInOut ~0.75);
      checkReal "CircInOut far above 1" (0.5, ease CircInOut 1.75)
    end

  fun section10_duplicates () =
    let
      fun fr (at, value) = { at = at, easing = Linear, value = value }
      val head = [fr (0.0, 5.0), fr (0.0, 7.0), fr (1.0, 9.0)]
      val mid  = [fr (0.0, 1.0), fr (1.0, 5.0), fr (1.0, 7.0), fr (2.0, 9.0)]
      val tail = [fr (0.0, 1.0), fr (1.0, 5.0), fr (1.0, 7.0)]
      val s = sample lerp
    in
      Harness.section "frames that share a time";
      checkReal "pair at the head: later frame wins" (7.0, s head 0.0);
      checkReal "pair at the head: just after" (7.0, s head 1E~9);
      checkReal "pair at the head: before it, first frame" (5.0, s head ~1.0);
      checkReal "pair in the middle" (7.0, s mid 1.0);
      checkReal "pair at the end" (7.0, s tail 1.0);
      (* on a frame the value is returned as it is, not interpolated *)
      Harness.check "exactly on a frame"
        (List.all (fn t => sample (fn _ => fn _ => fn _ => "mixed")
                             [ { at = 0.0, easing = BackOut, value = "a" }
                             , { at = 1.0, easing = BackOut, value = "b" }
                             , { at = 2.0, easing = BackOut, value = "c" } ] t <> "mixed")
           [0.0, 1.0, 2.0])
    end

  fun run () =
    ( Harness.reset ()
    ; section1_linear ()
    ; section2_boundaries ()
    ; section3_monotonicity ()
    ; section4_tweenlerp ()
    ; section5_knownvalues ()
    ; section6_sample ()
    ; section7_bounds ()
    ; section8_continuity ()
    ; section9_outside ()
    ; section10_duplicates ()
    ; Harness.run ()
    )
end
