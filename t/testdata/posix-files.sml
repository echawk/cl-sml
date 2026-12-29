open Posix.FileSys
val name = OS.FileSys.tmpName ()
val () = let val out = TextIO.openOut name in TextIO.output (out, "12345"); TextIO.closeOut out end
val () = chmod (name, S.flags [S.irusr, S.iwusr, S.irgrp])
val () = (symlink {old = name, new = name ^ "s"}; link {old = name, new = name ^ "l"}; mkfifo (name ^ "p", S.irwxu))
val s = stat (name ^ "s") val l = lstat (name ^ "s") val h = stat (name ^ "l") val p = stat (name ^ "p")
fun b x = print (if x then "t" else "f")
val () = app b [ST.isReg s, ST.isLink s, ST.isLink l, ST.isReg l, ST.isFIFO p, ST.isDir (stat "/"), ST.ino s = ST.ino h, ST.ino s = ST.ino l, ST.dev s = ST.dev h]
val () = print (" " ^ Position.toString (ST.size s) ^ " " ^ Int.toString (ST.nlink s) ^ " " ^ SysWord.fmt StringCvt.OCT (S.toWord (ST.mode s)) ^ "\n")
val () = b (Time.> (Time.+ (ST.mtime s, Time.fromSeconds 60), Time.now ()))
val () = (ignore (stat (name ^ "none")); print "bad\n") handle OS.SysErr _ => print " none\n"
val () = app OS.FileSys.remove [name ^ "s", name ^ "l", name ^ "p", name]
