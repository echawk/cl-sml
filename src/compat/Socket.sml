(*
 * cl-sml: the types of the Basis Library's optional structure Socket, and
 * some of its functions, for programs that mention it to load.  There are no
 * sockets: every function raises OS.SysErr.
 *)

structure Socket =
struct
  local fun unsupported name = raise OS.SysErr ("Socket." ^ name ^ ": not supported", NONE) in
  datatype ('af, 'sock_type) sock = SOCK
  datatype 'af sock_addr = ADDR
  datatype dgram = DGRAM
  datatype 'mode stream = STREAM
  datatype passive = PASSIVE
  datatype active = ACTIVE
  datatype shutdown_mode = NO_RECVS | NO_SENDS | NO_RECVS_OR_SENDS
  type sock_desc = OS.IO.iodesc
  fun accept (_ : ('af, passive stream) sock)
      : ('af, active stream) sock * 'af sock_addr = unsupported "accept"
  fun bind (_ : ('af, 'st) sock, _ : 'af sock_addr) : unit = unsupported "bind"
  fun connect (_ : ('af, 'st) sock, _ : 'af sock_addr) : unit = unsupported "connect"
  fun listen (_ : ('af, passive stream) sock, _ : int) : unit = unsupported "listen"
  fun close (_ : ('af, 'st) sock) : unit = unsupported "close"
  fun shutdown (_ : ('af, 'mode stream) sock, _ : shutdown_mode) : unit = unsupported "shutdown"
  fun ioDesc (_ : ('af, 'st) sock) : OS.IO.iodesc = unsupported "ioDesc"
  fun sendVec (_ : ('af, active stream) sock, _ : Word8VectorSlice.slice) : int = unsupported "sendVec"
  fun sendArr (_ : ('af, active stream) sock, _ : Word8ArraySlice.slice) : int = unsupported "sendArr"
  fun recvVec (_ : ('af, active stream) sock, _ : int) : Word8Vector.vector = unsupported "recvVec"
  fun recvArr (_ : ('af, active stream) sock, _ : Word8ArraySlice.slice) : int = unsupported "recvArr"
  end
end
