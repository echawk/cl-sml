(*
 * (c) Andreas Rossberg 2001-2025
 *
 * Standard ML Basis Library
 *
 *)

structure OS =
struct
  open OS

  structure FileSys : OS_FILE_SYS =
  struct
    val getDir = use{b = "OS.FileSys.getDir"} : unit -> string
    val chDir  = use{b = "OS.FileSys.chDir"} : string -> unit
    val mkDir  = use{b = "OS.FileSys.mkDir"} : string -> unit
    val rmDir  = use{b = "OS.FileSys.rmDir"} : string -> unit
    val isDir  = use{b = "OS.FileSys.isDir"} : string -> bool
    val isLink = use{b = "OS.FileSys.isLink"} : string -> bool

    (* A directory stream reads the entries listed when it was opened. *)
    type dirstream = string list * string list ref
    val listDir = use{b = "OS.FileSys.listDir"} : string -> string list
    fun openDir name = let val names = listDir name in (names, ref names) end
    fun readDir (_, rest) =
        case !rest of [] => NONE | n :: ns => (rest := ns; SOME n)
    fun rewindDir (names, rest) = rest := names
    fun closeDir (_, rest) = rest := []

    (* cl-sml *)
    val fullPath = use{b = "OS.FileSys.fullPath"} : string -> string
    val realPath = fullPath
    val modTime  = use{b = "OS.FileSys.modTime"} : string -> Time.time
    val setTime = use{b = "OS.FileSys.setTime"} : string * Time.time option -> unit
    val fileSize = use{b = "OS.FileSys.fileSize"} : string -> Position.int
    val remove   = use{b = "OS.FileSys.remove"} : string -> unit
    val rename   = use{b = "OS.FileSys.rename"}
                     : {old : string, new : string} -> unit
    datatype access_mode = A_READ | A_WRITE | A_EXEC
    val exists   = use{b = "OS.FileSys.exists"} : string -> bool
    val may      = use{b = "OS.FileSys.access"} : string * string -> bool
    fun access(name, modes) =
        exists name andalso
        List.all (fn mode => may(name, case mode of A_READ => "r" | A_WRITE => "w" | A_EXEC => "x"))
                 modes
    val tmpName  = use{b = "OS.FileSys.tmpName"} : unit -> string
    val readLink = use{b = "OS.FileSys.readLink"} : string -> string

    (* A file is known by its full path, without symbolic links. *)
    type file_id = string
    val fileId   = fullPath
    fun hash id  = CharVector.foldl (fn (c, h) => 0w31 * h + Word.fromInt(Char.ord c)) 0w7 id
    val compare  = String.compare
  end
end;
