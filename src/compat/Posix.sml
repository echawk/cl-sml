(*
 * cl-sml: the part of the Basis Library's optional structure Posix that the
 * rest of the Basis Library can express: reading and writing files through
 * descriptors, directories, and what a file's name tells about it.
 *
 * - A descriptor is a BinIO stream; O.excl, O.nonblock and the permissions of
 *   new files are ignored.
 * - A file's owner, inode, device and mode are not known, and processes
 *   cannot be made: those functions raise OS.SysErr.
 *)

structure Posix =
struct
  local
    fun unsupported name = raise OS.SysErr ("Posix." ^ name ^ ": not supported", NONE)
    datatype desc = IN of BinIO.instream | OUT of BinIO.outstream
                  | STDIN | STDOUT | STDERR | CLOSED
    type fd = desc ref
    val stdin = ref STDIN and stdout = ref STDOUT and stderr = ref STDERR

    fun failing f x = f x
        handle IO.Io {cause = e as OS.SysErr _, ...} => raise e
             | IO.Io {name, function, ...} => raise OS.SysErr (function ^ ": " ^ name, NONE)
  in
  structure Error =
  struct
    type syserror = OS.syserror
    val errorMsg = OS.errorMsg
    val errorName = OS.errorName
    val syserror = OS.syserror
    (* Their numbers are not known here. *)
    fun toWord (_ : syserror) : SysWord.word = unsupported "Error.toWord"
    fun fromWord (_ : SysWord.word) : syserror = unsupported "Error.fromWord"
    local
      fun e name = valOf (OS.syserror name)
    in
      val acces = e "acces" val again = e "again" val badf = e "badf" val busy = e "busy"
      val child = e "child" val deadlk = e "deadlk" val exist = e "exist"
      val fault = e "fault" val fbig = e "fbig" val inprogress = e "inprogress"
      val intr = e "intr" val inval = e "inval" val io = e "io" val isdir = e "isdir"
      val loop = e "loop" val mfile = e "mfile" val mlink = e "mlink"
      val msgsize = e "msgsize" val nametoolong = e "nametoolong" val nfile = e "nfile"
      val nodev = e "nodev" val noent = e "noent" val noexec = e "noexec"
      val nolck = e "nolck" val nomem = e "nomem" val nospc = e "nospc"
      val nosys = e "nosys" val notdir = e "notdir" val notempty = e "notempty"
      val notsup = e "notsup" val notty = e "notty" val nxio = e "nxio"
      val perm = e "perm" val pipe = e "pipe" val range = e "range" val rofs = e "rofs"
      val spipe = e "spipe" val srch = e "srch" val toobig = e "toobig"
      val xdev = e "xdev" val badmsg = e "badmsg" val canceled = e "canceled"
      val dom = e "dom"
    end
  end

  structure Signal =
  struct
    type signal = SysWord.word
    fun toWord s = s
    fun fromWord s = s
    local
      (* The numbers of Linux and those of macOS and the BSDs *)
      val linux = List.exists (fn (n, v) => n = "sysname" andalso v = "Linux") (ClSml.uname ())
      fun number (l : signal, b : signal) = if linux then l else b
    in
      val hup : signal = 0w1 val int : signal = 0w2 val quit : signal = 0w3
      val ill : signal = 0w4 val abrt : signal = 0w6 val fpe : signal = 0w8
      val kill : signal = 0w9 val segv : signal = 0w11 val pipe : signal = 0w13
      val alrm : signal = 0w14 val term : signal = 0w15
      val bus = number (0w7, 0w10) val usr1 = number (0w10, 0w30)
      val usr2 = number (0w12, 0w31) val chld = number (0w17, 0w20)
      val cont = number (0w18, 0w19) val stop = number (0w19, 0w17)
      val tstp = number (0w20, 0w18) val ttin : signal = 0w21 val ttou : signal = 0w22
    end
  end

  structure Process =
  struct
    type signal = Signal.signal
    type pid = int
    datatype waitpid_arg = W_ANY_CHILD | W_CHILD of pid | W_SAME_GROUP | W_GROUP of pid
    datatype killpid_arg = K_PROC of pid | K_SAME_GROUP | K_GROUP of pid
    datatype exit_status = W_EXITED | W_EXITSTATUS of Word8.word
                         | W_SIGNALED of signal | W_STOPPED of signal
    structure W =
    struct
      type flags = SysWord.word
      val untraced : flags = 0w2
      val flags : flags list -> flags = List.foldl SysWord.orb 0w0
    end
    val wordToPid = SysWord.toInt
    val pidToWord = SysWord.fromInt
    fun fork () = case ClSml.Process.fork () of 0 => NONE | pid => SOME pid
    (* The program runs in a process of its own, for which this one waits. *)
    fun become (program, arguments) =
        ClSml.exitNow (ClSml.Process.wait (ClSml.Process.start (program, arguments, false)))
    fun rest arguments = if null arguments then [] else tl arguments
    fun execp (program, arguments) = become (program, rest arguments)
    fun exec (program, arguments) = become (program, rest arguments)
    fun exece (program, arguments, environment) =
        become ("/usr/bin/env", "-i" :: environment @ program :: rest arguments)
    fun exitStatus code = if code = 0 then W_EXITED else W_EXITSTATUS (Word8.fromInt code)
    fun childError name = raise OS.SysErr ("Process." ^ name ^ ": no child process", NONE)
    (* The children are those that ClSml.Process has started. *)
    fun waitOne pid = (pid, exitStatus (ClSml.Process.wait pid))
    fun waitAny () =
        case ClSml.Process.children () of
            [] => childError "wait"
          | pids => (case List.find ClSml.Process.ended pids of
                         SOME pid => waitOne pid
                       | NONE => (OS.Process.sleep (Time.fromMilliseconds 5); waitAny ()))
    val wait = waitAny
    fun waitpid (W_CHILD pid, _ : W.flags list) = waitOne pid
      | waitpid _ = waitAny ()
    fun waitpid_nh (which, flags) =
        let
          val pids = case which of W_CHILD pid => [pid] | _ => ClSml.Process.children ()
        in
          case pids of
              [] => childError "waitpid_nh"
            | _ => Option.map waitOne (List.find ClSml.Process.ended pids)
        end
    fun kill (K_PROC pid, signal) = ClSml.Process.kill (pid, SysWord.toInt signal)
      | kill _ = unsupported "Process.kill"
    fun fromStatus s = exitStatus (ClSml.Process.exitCode s)
    (* At once, as _exit does: no atExit actions, no buffers written *)
    fun exit (w : Word8.word) =
        ClSml.exitNow (Word8.toInt w)
    fun sleep t = (OS.Process.sleep t; Time.zeroTime)
    fun alarm (_ : Time.time) : Time.time = unsupported "Process.alarm"
    fun pause () : unit = unsupported "Process.pause"
  end

  structure FileSys =
  struct
    type file_desc = fd
    type uid = SysWord.word
    type gid = SysWord.word
    type ino = SysWord.word
    type dev = SysWord.word
    type dirstream = OS.FileSys.dirstream
    val stdin = stdin val stdout = stdout val stderr = stderr
    val opendir = OS.FileSys.openDir
    val readdir = OS.FileSys.readDir
    val rewinddir = OS.FileSys.rewindDir
    val closedir = OS.FileSys.closeDir
    val chdir = OS.FileSys.chDir
    val getcwd = OS.FileSys.getDir
    val unlink = OS.FileSys.remove
    val rmdir = OS.FileSys.rmDir
    val rename = OS.FileSys.rename
    val readlink = OS.FileSys.readLink

    structure S =
    struct
      type mode = SysWord.word
      fun toWord m = m
      fun fromWord m = m
      val flags = List.foldl SysWord.orb 0w0
      val irwxu : mode = 0wx1C0 val irusr : mode = 0wx100 val iwusr : mode = 0wx80
      val ixusr : mode = 0wx40 val irwxg : mode = 0wx38 val irgrp : mode = 0wx20
      val iwgrp : mode = 0wx10 val ixgrp : mode = 0wx8 val irwxo : mode = 0wx7
      val iroth : mode = 0wx4 val iwoth : mode = 0wx2 val ixoth : mode = 0wx1
      val isuid : mode = 0wx800 val isgid : mode = 0wx400
      fun anySet (a, b) = SysWord.andb (a, b) <> 0w0
      fun allSet (a, b) = SysWord.andb (a, b) = a
    end

    structure O =
    struct
      type flags = SysWord.word
      fun toWord f = f
      fun fromWord f = f
      val flags = List.foldl SysWord.orb 0w0
      val append : flags = 0wx400 val excl : flags = 0wx80 val noctty : flags = 0wx100
      val nonblock : flags = 0wx800 val sync : flags = 0wx1000 val trunc : flags = 0wx200
      fun anySet (a, b) = SysWord.andb (a, b) <> 0w0
      fun allSet (a, b) = SysWord.andb (a, b) = a
    end

    datatype open_mode = O_RDONLY | O_WRONLY | O_RDWR

    fun mkdir (name, _ : S.mode) = OS.FileSys.mkDir name
    fun run (command, arguments) =
        if ClSml.Process.wait (ClSml.Process.start (command, arguments, false)) = 0 then ()
        else raise OS.SysErr (String.concatWith " " (command :: arguments), NONE)
    fun octal (mode : S.mode) = SysWord.fmt StringCvt.OCT mode
    fun mkfifo (name, mode) = run ("mkfifo", ["-m", octal mode, name])
    fun umask (_ : S.mode) : S.mode = unsupported "FileSys.umask"
    fun fchmod (_ : file_desc, _ : S.mode) : unit = unsupported "FileSys.fchmod"
    fun chown (_ : string, _ : uid, _ : gid) : unit = unsupported "FileSys.chown"
    fun fchown (_ : file_desc, _ : uid, _ : gid) : unit = unsupported "FileSys.fchown"
    fun utime (name, NONE) = OS.FileSys.setTime (name, NONE)
      | utime (name, SOME {actime = _ : Time.time, modtime}) =
        OS.FileSys.setTime (name, SOME modtime)
    fun ftruncate (_ : file_desc, _ : Position.int) : unit = unsupported "FileSys.ftruncate"
    fun pathconf (_ : string, _ : string) : SysWord.word option = unsupported "FileSys.pathconf"
    fun fpathconf (_ : file_desc, _ : string) : SysWord.word option =
        unsupported "FileSys.fpathconf"
    fun wordToIno (w : SysWord.word) : ino = w
    fun wordToDev (w : SysWord.word) : dev = w

    fun openf' (name, mode, flags, creates) =
        case mode of
          O_RDONLY => ref (IN (failing BinIO.openIn name))
        | _ =>
          if not creates andalso not (OS.FileSys.access (name, []))
          then raise OS.SysErr ("No such file or directory", NONE)
          else if O.anySet (O.trunc, flags) orelse not (OS.FileSys.access (name, []))
          then ref (OUT (failing BinIO.openOut name))
          else if O.anySet (O.append, flags)
          then ref (OUT (failing BinIO.openAppend name))
          else unsupported "FileSys.openf for writing without trunc or append"
    fun openf (name, mode, flags) = openf' (name, mode, flags, false)
    fun createf (name, mode, flags, _ : S.mode) = openf' (name, mode, flags, true)
    fun creat (name, _ : S.mode) = openf' (name, O_WRONLY, O.trunc, true)

    datatype access_mode = A_READ | A_WRITE | A_EXEC
    fun access (name, modes) =
        OS.FileSys.access (name, map (fn A_READ => OS.FileSys.A_READ | A_WRITE => OS.FileSys.A_WRITE
                                       | A_EXEC => OS.FileSys.A_EXEC) modes)

    structure ST =
    struct
      (* The fields that ClSml.fileStatus gives, or a descriptor's size *)
      datatype stat = STAT of int list | OPEN of {size : Position.int}
      fun field (i, name) (STAT fields) = List.nth (fields, i)
        | field (_, name) _ = unsupported ("FileSys.ST." ^ name ^ " of a descriptor")
      fun word f s = SysWord.fromInt (field f s)
      fun time f s = Time.fromSeconds (Int.toLarge (field f s))
      fun size (OPEN {size}) = size
        | size s = Position.fromInt (field (6, "size") s)
      val atime = time (7, "atime") val mtime = time (8, "mtime")
      val ctime = time (9, "ctime")
      val dev : stat -> dev = word (0, "dev") val ino : stat -> ino = word (1, "ino")
      val nlink = field (3, "nlink")
      val uid : stat -> uid = word (4, "uid") val gid : stat -> gid = word (5, "gid")
      val whole = word (2, "mode")
      fun mode s : S.mode = SysWord.andb (whole s, 0wxFFF)
      fun kind w (s as STAT _) = SysWord.andb (whole s, 0wxF000) = w
        | kind w _ = w = 0wx8000
      val isDir = kind 0wx4000 val isLink = kind 0wxA000 val isReg = kind 0wx8000
      val isChr = kind 0wx2000 val isBlk = kind 0wx6000 val isFIFO = kind 0wx1000
      val isSock = kind 0wxC000
    end

    fun stat name = ST.STAT (ClSml.fileStatus (name, true))
    fun lstat name = ST.STAT (ClSml.fileStatus (name, false))
    (* The size: what is left to read, which then stays in the stream. *)
    fun fstat (ref (IN s)) =
        let val rest = BinIO.StreamIO.inputAll (BinIO.getInstream s)
        in ST.OPEN {size = Position.fromInt (Word8Vector.length (#1 rest))} end
      | fstat _ = unsupported "FileSys.fstat of an output descriptor"

    fun fdToWord fd = if fd = stdin then 0w0 : SysWord.word else if fd = stdout then 0w1
                      else if fd = stderr then 0w2 else unsupported "FileSys.fdToWord"
    fun wordToFD w = if w = (0w0 : SysWord.word) then stdin else if w = 0w1 then stdout
                     else if w = 0w2 then stderr else unsupported "FileSys.wordToFD"
    fun fdToIOD fd = ClSml.ioDesc (SysWord.toInt (fdToWord fd))
    fun iodToFD d = List.find (fn fd => fdToIOD fd = d) [stdin, stdout, stderr]
    fun inoToWord i = i
    fun devToWord d = d
    fun symlink {old, new} = run ("ln", ["-s", old, new])
    fun link {old, new} = run ("ln", [old, new])
    fun chmod (name, mode) = run ("chmod", [octal mode, name])
  end

  structure IO =
  struct
    type file_desc = fd
    type pid = Process.pid
    fun close fd =
        (case !fd of IN s => failing BinIO.closeIn s | OUT s => failing BinIO.closeOut s | _ => ();
         fd := CLOSED)
    fun readVec (ref (IN s), n) = failing BinIO.inputN (s, n)
      | readVec (ref STDIN, n) = Byte.stringToBytes (TextIO.inputN (TextIO.stdIn, n))
      | readVec _ = raise OS.SysErr ("Bad file descriptor", NONE)
    fun readArr (fd, slice) =
        let val (a, i, n) = Word8ArraySlice.base slice
            val v = readVec (fd, n)
        in Word8Array.copyVec {src = v, dst = a, di = i}; Word8Vector.length v end
    fun writeVec (fd, slice) =
        let val v = Word8VectorSlice.vector slice
        in case !fd of
             OUT s => (failing BinIO.output (s, v); failing BinIO.flushOut s)
           | STDOUT => (TextIO.output (TextIO.stdOut, Byte.bytesToString v);
                        TextIO.flushOut TextIO.stdOut)
           | STDERR => TextIO.output (TextIO.stdErr, Byte.bytesToString v)
           | _ => raise OS.SysErr ("Bad file descriptor", NONE);
           Word8Vector.length v
        end
    fun writeArr (fd, slice) =
        writeVec (fd, Word8VectorSlice.full (Word8ArraySlice.vector slice))
    fun dup (fd : file_desc) : file_desc = unsupported "IO.dup"
    fun dup2 {old = _ : file_desc, new = _ : file_desc} : unit = unsupported "IO.dup2"
    fun pipe () : {infd : file_desc, outfd : file_desc} = unsupported "IO.pipe"
    fun dupfd {old = _ : file_desc, base = _ : file_desc} : file_desc = unsupported "IO.dupfd"
    fun fsync (_ : file_desc) : unit = unsupported "IO.fsync"
    datatype whence = SEEK_SET | SEEK_CUR | SEEK_END
    fun lseek (_ : file_desc, _ : Position.int, _ : whence) : Position.int =
        unsupported "IO.lseek"
    structure FD =
    struct
      type flags = SysWord.word
      val cloexec : flags = 0w1
      val flags : flags list -> flags = List.foldl SysWord.orb 0w0
    end
    structure O = FileSys.O
    datatype open_mode = datatype FileSys.open_mode
    fun getfd (_ : file_desc) : FD.flags = unsupported "IO.getfd"
    fun setfd (_ : file_desc, _ : FD.flags) : unit = unsupported "IO.setfd"
    fun getfl (_ : file_desc) : O.flags * open_mode = unsupported "IO.getfl"
    fun setfl (_ : file_desc, _ : O.flags) : unit = unsupported "IO.setfl"
  end

  structure ProcEnv =
  struct
    type pid = Process.pid
    type uid = SysWord.word
    type gid = SysWord.word
    type file_desc = fd
    val uidToWord : uid -> SysWord.word = fn w => w
    val wordToUid : SysWord.word -> uid = fn w => w
    val gidToWord : gid -> SysWord.word = fn w => w
    val wordToGid : SysWord.word -> gid = fn w => w
    val getenv = OS.Process.getEnv
    fun time () = Time.now ()
    fun getpid () : pid = unsupported "ProcEnv.getpid"
    fun getppid () : pid = unsupported "ProcEnv.getppid"
    fun getuid () : uid = unsupported "ProcEnv.getuid"
    fun geteuid () : uid = unsupported "ProcEnv.geteuid"
    fun getgid () : gid = unsupported "ProcEnv.getgid"
    fun getegid () : gid = unsupported "ProcEnv.getegid"
    fun setuid (_ : uid) : unit = unsupported "ProcEnv.setuid"
    fun setgid (_ : gid) : unit = unsupported "ProcEnv.setgid"
    fun getgroups () : gid list = unsupported "ProcEnv.getgroups"
    fun getlogin () : string = unsupported "ProcEnv.getlogin"
    fun getpgrp () : pid = unsupported "ProcEnv.getpgrp"
    fun setsid () : pid = unsupported "ProcEnv.setsid"
    fun setpgid {pid = _ : pid option, pgid = _ : pid option} : unit =
        unsupported "ProcEnv.setpgid"
    val uname = ClSml.uname
    (* the times of children are not known *)
    fun times () =
        let val {usr, sys} = Timer.checkCPUTimer (Timer.totalCPUTimer ()) in
          {elapsed = Timer.checkRealTimer (Timer.totalRealTimer ()),
           utime = usr, stime = sys, cutime = Time.zeroTime, cstime = Time.zeroTime}
        end
    fun environ () : string list = unsupported "ProcEnv.environ"
    fun ctermid () = "/dev/tty"
    fun ttyname (_ : file_desc) : string = unsupported "ProcEnv.ttyname"
    fun isatty (_ : file_desc) = false
    fun sysconf (_ : string) : SysWord.word = unsupported "ProcEnv.sysconf"
  end

  structure SysDB =
  struct
    type uid = ProcEnv.uid
    type gid = ProcEnv.gid
    structure Passwd =
    struct
      type passwd = {name : string, uid : uid, gid : gid, home : string, shell : string}
      val name : passwd -> string = #name
      val uid : passwd -> uid = #uid
      val gid : passwd -> gid = #gid
      val home : passwd -> string = #home
      val shell : passwd -> string = #shell
    end
    structure Group =
    struct
      type group = {name : string, gid : gid, members : string list}
      val name : group -> string = #name
      val gid : group -> gid = #gid
      val members : group -> string list = #members
    end
    fun getgrgid (_ : gid) : Group.group = unsupported "SysDB.getgrgid"
    fun getgrnam (_ : string) : Group.group = unsupported "SysDB.getgrnam"
    fun getpwuid (_ : uid) : Passwd.passwd = unsupported "SysDB.getpwuid"
    fun getpwnam (_ : string) : Passwd.passwd = unsupported "SysDB.getpwnam"
  end
  end
end
