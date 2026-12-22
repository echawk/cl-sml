(* List and ListPair library, int elements; count-graphs' and logic's shape. *)
fun upto (a, b) = if a > b then [] else a :: upto (a + 1, b);
fun insert (x : int) [] = [x] | insert x (y :: ys) = if x <= y then x :: y :: ys else y :: insert x ys;
fun qsort [] = [] | qsort ((p : int) :: xs) =
  let val (a, b) = List.partition (fn x => x < p) xs in qsort a @ (p :: qsort b) end;
fun queens n =
  let fun safe (q, qs) = let fun ok ([], _) = true | ok (x :: xs, d) = x <> q andalso abs (x - q) <> d andalso ok (xs, d + 1) in ok (qs, 1) end
      fun place 0 = [[]] | place k = List.concat (List.map (fn qs => List.mapPartial (fn q => if safe (q, qs) then SOME (q :: qs) else NONE) (upto (1, n))) (place (k - 1)))
  in length (place n) end;
fun benchmark () =
  let val l = List.tabulate (100000, fn i => (i * 7919) mod 100003)
      fun go 0 a = a | go n a = go (n - 1) (a + List.nth (qsort l, n) + List.foldl op+ 0 (List.map (fn x => x * 2) l)
        + ListPair.foldl (fn (x, y, z) => (x * y + z) mod 1000003) 0 (l, rev l) + length (List.filter (fn x => x mod 3 = 0) l))
  in go 5 0 + queens 8 end;
