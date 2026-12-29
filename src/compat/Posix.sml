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
  end

  structure Signal =
  struct
    type signal = SysWord.word
    fun toWord s = s
    fun fromWord s = s
    val hup : signal = 0w1 val int : signal = 0w2 val quit : signal = 0w3
    val ill : signal = 0w4 val abrt : signal = 0w6 val fpe : signal = 0w8
    val kill : signal = 0w9 val usr1 : signal = 0w10 val segv : signal = 0w11
    val usr2 : signal = 0w12 val pipe : signal = 0w13 val alrm : signal = 0w14
    val term : signal = 0w15
  end

  structure Process =
  struct
    type signal = Signal.signal
    type pid = int
    datatype exit_status = W_EXITED | W_EXITSTATUS of Word8.word
                         | W_SIGNALED of signal | W_STOPPED of signal
    fun fork () : pid option = unsupported "Process.fork"
    fun exec (_ : string * string list) = unsupported "Process.exec"
    fun execp (_ : string * string list) = unsupported "Process.execp"
    (* At once, as _exit does: no atExit actions, no buffers written *)
    fun exit (w : Word8.word) =
        ClSml.exitNow (Word8.toInt w)
    fun sleep t = (OS.Process.sleep t; Time.zeroTime)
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
      datatype stat = NAMED of string | OPEN of {size : Position.int}
      fun size (NAMED name) = OS.FileSys.fileSize name
        | size (OPEN {size}) = size
      fun mtime (NAMED name) = OS.FileSys.modTime name
        | mtime _ = unsupported "FileSys.ST.mtime of a descriptor"
      val atime = mtime and ctime = mtime
      fun isDir (NAMED name) = OS.FileSys.isDir name | isDir _ = false
      fun isLink (NAMED name) = OS.FileSys.isLink name | isLink _ = false
      fun isReg s = not (isDir s) andalso not (isLink s)
      fun isChr (_ : stat) = false
      fun isBlk (_ : stat) = false
      fun isFIFO (_ : stat) = false
      fun isSock (_ : stat) = false
      fun mode (_ : stat) : S.mode = unsupported "FileSys.ST.mode"
      fun ino (_ : stat) : ino = unsupported "FileSys.ST.ino"
      fun dev (_ : stat) : dev = unsupported "FileSys.ST.dev"
      fun nlink (_ : stat) : int = unsupported "FileSys.ST.nlink"
      fun uid (_ : stat) : uid = unsupported "FileSys.ST.uid"
      fun gid (_ : stat) : gid = unsupported "FileSys.ST.gid"
    end

    fun lstat name = if OS.FileSys.access (name, []) then ST.NAMED name
                     else raise OS.SysErr ("No such file or directory", NONE)
    val stat = lstat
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
    fun symlink {old = _ : string, new = _ : string} : unit = unsupported "FileSys.symlink"
    fun link {old = _ : string, new = _ : string} : unit = unsupported "FileSys.link"
    fun chmod (_ : string, _ : S.mode) : unit = unsupported "FileSys.chmod"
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
  end

  structure ProcEnv =
  struct
    type uid = SysWord.word
    type gid = SysWord.word
    type file_desc = fd
    val getenv = OS.Process.getEnv
    fun time () = Time.now ()
    fun getpid () : Process.pid = unsupported "ProcEnv.getpid"
    fun environ () : string list = unsupported "ProcEnv.environ"
    fun isatty (_ : file_desc) = false
  end
  end
end
