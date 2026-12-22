(* Array2 of reals: matrix product; the Basis's containers at real. *)
fun mult (a, b, n) =
  let val c = Array2.array (n, n, 0.0)
      fun dot (i, j, k, s) = if k >= n then s else dot (i, j, k + 1, s + Array2.sub (a, i, k) * Array2.sub (b, k, j))
      fun go (i, j) = if i >= n then () else if j >= n then go (i + 1, 0)
                      else (Array2.update (c, i, j, dot (i, j, 0, 0.0)); go (i, j + 1))
  in go (0, 0); c end;
fun benchmark () =
  let val n = 160
      val a = Array2.tabulate Array2.RowMajor (n, n, fn (i, j) => real (i + j) / 100.0)
      val b = Array2.tabulate Array2.RowMajor (n, n, fn (i, j) => real (i - j) / 100.0)
      val c = mult (a, b, n)
  in Real.round (Array2.sub (c, 7, 11) + Array2.sub (c, 100, 3)) end;
