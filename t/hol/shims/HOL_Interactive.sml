(* For tools-poly/holinteractive.ML, which is for Poly/ML's read-eval-print
   loop: translated sources bracket their `open's with these. *)
structure HOL_Interactive =
struct
  val noisy_open = ref false
  fun toggle_quietdec () = true
  fun amquiet () = true
  fun print_banner (emit : string -> unit) = ()
  fun setquietp (b : bool) = true
  fun start_open () = ()
  fun end_open () = ()
  fun reset_open () = ()
end
