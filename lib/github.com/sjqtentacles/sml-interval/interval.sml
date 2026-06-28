structure Interval :> INTERVAL =
struct
  type ivl = { lo : real, hi : real }

  exception Divide

  fun nudge (x : real) : real = Real.abs x * 1e~14 + 1e~300

  fun make (lo : real, hi : real) : ivl =
    if lo > hi then raise Fail "Interval.make: lo > hi"
    else {lo=lo, hi=hi}

  fun singleton (x : real) : ivl = {lo=x, hi=x}

  fun width ({lo, hi} : ivl) : real = hi - lo
  fun mid   ({lo, hi} : ivl) : real = (lo + hi) / 2.0

  fun contains ({lo, hi} : ivl) (x : real) : bool = lo <= x andalso x <= hi

  fun hull (a : ivl) (b : ivl) : ivl =
    {lo = Real.min (#lo a, #lo b), hi = Real.max (#hi a, #hi b)}

  fun intersect (a : ivl) (b : ivl) : ivl option =
    let val lo = Real.max (#lo a, #lo b)
        val hi = Real.min (#hi a, #hi b)
    in if lo <= hi then SOME {lo=lo, hi=hi} else NONE end

  fun add ({lo=a, hi=b} : ivl) ({lo=c, hi=d} : ivl) : ivl =
    let val lo = a + c
        val hi = b + d
        val n  = nudge (Real.abs lo + Real.abs hi)
    in {lo = lo - n, hi = hi + n} end

  fun neg ({lo, hi} : ivl) : ivl = {lo = ~hi, hi = ~lo}

  fun sub (a : ivl) (b : ivl) : ivl = add a (neg b)

  fun mul ({lo=a, hi=b} : ivl) ({lo=c, hi=d} : ivl) : ivl =
    let val p0 = a*c
        val p1 = a*d
        val p2 = b*c
        val p3 = b*d
        val lo = Real.min (Real.min (p0, p1), Real.min (p2, p3))
        val hi = Real.max (Real.max (p0, p1), Real.max (p2, p3))
        val n  = nudge (Real.abs lo + Real.abs hi)
    in {lo = lo - n, hi = hi + n} end

  fun divide (a : ivl) ({lo=c, hi=d} : ivl) : ivl =
    if c <= 0.0 andalso d >= 0.0 then raise Divide
    else mul a {lo = 1.0/d, hi = 1.0/c}

  fun abs_ ({lo, hi} : ivl) : ivl =
    if lo >= 0.0 then {lo=lo, hi=hi}
    else if hi <= 0.0 then {lo = ~hi, hi = ~lo}
    else {lo=0.0, hi=Real.max (~lo, hi)}

  fun sqr ({lo, hi} : ivl) : ivl =
    if lo >= 0.0 then
      let val n = nudge (hi*hi)
      in {lo = lo*lo, hi = hi*hi + n} end
    else if hi <= 0.0 then
      let val n = nudge (lo*lo)
      in {lo = hi*hi, hi = lo*lo + n} end
    else
      let val m = Real.max (~lo, hi)
          val n = nudge (m*m)
      in {lo = 0.0, hi = m*m + n} end

  fun sqrt_ ({lo, hi} : ivl) : ivl =
    if lo < 0.0 then raise Fail "Interval.sqrt_: lo < 0"
    else
      let val slo = Math.sqrt lo
          val shi = Math.sqrt hi
      in {lo = slo - nudge slo, hi = shi + nudge shi} end

  fun exp_ ({lo, hi} : ivl) : ivl =
    let val elo = Math.exp lo
        val ehi = Math.exp hi
    in {lo = elo - nudge elo, hi = ehi + nudge ehi} end

  fun ln_ ({lo, hi} : ivl) : ivl =
    if lo <= 0.0 then raise Fail "Interval.ln_: lo <= 0"
    else
      let val llo = Math.ln lo
          val lhi = Math.ln hi
      in {lo = llo - nudge (Real.abs llo), hi = lhi + nudge (Real.abs lhi)} end

  fun sin_ ({lo, hi} : ivl) : ivl =
    let
      val pi  = Math.pi
      val pi2 = 2.0 * pi
      val w   = hi - lo
    in
      if w >= pi2 then {lo = ~1.0, hi = 1.0}
      else
        let
          val slo = Math.sin lo
          val shi = Math.sin hi
          val mn  = ref (Real.min (slo, shi))
          val mx  = ref (Real.max (slo, shi))
          (* Check if any peak (pi/2 + 2k*pi) lies in [lo, hi] *)
          val kMin = Real.fromInt (Real.ceil ((lo - pi/2.0) / pi2))
          val kMax = Real.fromInt (Real.floor ((hi - pi/2.0) / pi2))
          val ()   = if kMin <= kMax then mx := 1.0 else ()
          (* Check if any trough (-pi/2 + 2k*pi) lies in [lo, hi] *)
          val tMin = Real.fromInt (Real.ceil ((lo + pi/2.0) / pi2))
          val tMax = Real.fromInt (Real.floor ((hi + pi/2.0) / pi2))
          val ()   = if tMin <= tMax then mn := ~1.0 else ()
          val n    = nudge 1.0
        in {lo = !mn - n, hi = !mx + n} end
    end

  fun cos_ (x : ivl) : ivl = sin_ (add x {lo = ~(Math.pi/2.0), hi = ~(Math.pi/2.0)})

  fun intervalNewton {f, fPrime, x0, tol} =
    let
      fun narrow (x : ivl) : ivl list =
        let
          val m    = mid x
          val fm   = f (singleton m)
          val fp   = fPrime x
          val step = divide fm fp
          val nx   = sub (singleton m) step
        in
          case intersect x nx of
            NONE    => []
          | SOME x' => [x']
        end handle Divide => [x]

      fun go (x : ivl) iter : ivl list =
        if iter > 100 then [x]
        else if width x < tol then [x]
        else
          let val narrowed = narrow x
          in case narrowed of
               []    => []
             | [x'] =>
                 if width x' < tol then [x']
                 else if width x' >= width x * 0.9 then [x']
                 else go x' (iter+1)
             | xs => List.concat (List.map (fn xi => go xi (iter+1)) xs)
          end

      val raw = go x0 0

      fun refine [] = []
        | refine (x :: rest) =
            if width x < tol then x :: refine rest
            else
              let val narrowed = narrow x
              in case narrowed of
                   []    => refine rest
                 | [x'] =>
                     if width x' < tol then x' :: refine rest
                     else refine (x' :: rest)
                 | xs   => refine (xs @ rest)
              end
    in refine raw end
end
