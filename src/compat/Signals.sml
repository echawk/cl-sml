(*
 * cl-sml: enough of SML/NJ's structure Signals to load programs that set
 * handlers.  No signal is ever delivered to them, so TimeLimit.timeLimit of
 * the SML/NJ Library runs its function to the end.
 *)

structure Signals =
struct
  datatype signal = SIG of string
  datatype sig_action = IGNORE | DEFAULT | HANDLER of signal * int * unit SMLofNJ.Cont.cont -> unit SMLofNJ.Cont.cont
  val sigHUP = SIG "HUP"
  val sigINT = SIG "INT"
  val sigTERM = SIG "TERM"
  val sigQUIT = SIG "QUIT"
  val sigALRM = SIG "ALRM"
  fun toString (SIG name) = name
  fun setHandler (_ : signal, action : sig_action) = action
  fun overrideHandler (_ : signal, action : sig_action) = action
  fun inqHandler (_ : signal) = DEFAULT
end
