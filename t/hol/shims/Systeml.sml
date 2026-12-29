(* Stands in for the Systeml structure that HOL's configuration makes from
   tools/Holmake/unix-systeml.sml. *)
structure Systeml :> Systeml = struct
  fun protect s =
    if List.exists (fn c => not (Char.isAlphaNum c orelse Char.contains "/._-+=:," c)) (explode s)
    then "'" ^ String.translate (fn #"'" => "'\\''" | c => str c) s ^ "'" else s
  fun systeml l = OS.Process.system (String.concatWith " " (map protect l))
  val system_ps = OS.Process.system
  fun systeml_out {outfile} l =
    OS.Process.system (String.concatWith " " (map protect l) ^ " > " ^ protect outfile ^ " 2>&1")
  fun exec (command, args) = OS.Process.exit (systeml (command :: tl args))
  fun xable_string s = s
  fun mk_xable file = systeml ["chmod", "a+x", file]
  fun emit_hol_script (_ : string) (_ : {boss_qend : string, bare_qend : string}) = OS.Process.failure
  fun find_my_path () = CommandLine.name ()

  val HOLDIR = case OS.Process.getEnv "HOLDIR" of SOME d => d | NONE => raise Fail "HOLDIR is not set"
  val POLYMLLIBDIR = ""  val POLY = ""  val POLYC = ""  val POLY_VERSION = 0
  val POLY_LDFLAGS : string list = []  val POLY_LDFLAGS_STATIC : string list = []
  val CC = "cc"  val MOSMLDIR = ""  val OS = "linux"
  val DEPDIR = ".hol/make-deps"  val LOGDIR = ".hol/logs"
  val GNUMAKE = "make"  val DYNLIB = false  val ML_SYSNAME = "clsml"
  val DOT_PATH : string option = NONE
  val MV = "/bin/mv"  val CP = "/bin/cp"  val clone_cmd : string option = NONE
  val SHASUM = "sha1sum"
  val DEFAULT_STATE = HOLDIR ^ "/bin/hol.state"
  val haveWord64 = true  val isUnix = true
  fun pointer_eq (_ : 'a * 'a) = false
  val canBindStr = false
  fun bindstr (s : string) = s
  val build_log_dir = HOLDIR ^ "/tools/build-logs"
  val build_log_file = build_log_dir ^ "/current-build-log"
  val make_log_file = "current-make-log"
  val build_after_reloc_envvar = "HOL_REBUILD_HEAPS_ONLY"
  val release = "Trindemossen"  val version = 2
end
