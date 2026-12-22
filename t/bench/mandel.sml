(* The benchmark suite's shape: curried local loops, a real step, a ref count. *)
val limit = 1000; val size = 256;
fun mandelbrot (xb, yb, sz) =
  let val sum = ref 0 val delta = sz / real size
      fun yl i = if i >= size then () else
        let val cim = yb - delta * real i
            fun xl j = if j >= size then () else
              let val cre = xb + delta * real j
                  fun lp (n, zr, zi) =
                    let val a = zr * zr val b = zi * zi val t = zr * zi
                    in if n >= limit orelse a + b > 4.0 then n else lp (n + 1, a - b + cre, t + t + cim) end
              in sum := !sum + lp (0, cre, cim); xl (j + 1) end
        in xl 0; yl (i + 1) end
  in yl 0; !sum end;
fun benchmark () = mandelbrot (~2.0, 1.25, 2.5);
