(* An RTS call that collects must keep its caller's code alive.  On Arm64 the
   RTS call stubs kept the return address only in a C callee-save register,
   which the collector does not scan.  saveChild copies the caller's code out
   of its code space, so a later collection freed the old copy the call
   returned into.  A child compiles a function too large to share an
   existing code space and calls it from an exit function compiled before
   it, so no other live code is in its space and the space is released if
   the code is freed. *)
case #lookupStruct (PolyML.globalNameSpace) "Unix" of
    SOME _ => ()
|   NONE => raise NotApplicable;

val saveFile = OS.FileSys.tmpName ();

val script =
    "val r = ref 0;\n\
    \val fref: (int -> int) ref = ref (fn _ => 0);\n\
    \val () = OS.Process.atExit (fn () => print (\"f returned \" ^ Int.toString (!fref 1) ^ \"\\n\"));\n\
    \fun f (n: int) =\n\
    \let\n\
    \  val heap = ref (List.tabulate (3000000, fn i => (i, i + 1)))\n" ^
    String.concat (List.tabulate (600, fn i =>
        "  val () = r := (!r * " ^ Int.toString (i + 3) ^ " + n + " ^ Int.toString i ^ ") mod 1000003\n")) ^
    "  val () = PolyML.SaveState.saveChild (\"" ^ String.toString saveFile ^ "\", 0)\n\
    \  val () = PolyML.fullGC ()\n\
    \in List.length (!heap) end;\n\
    \val () = fref := f;\n";

val proc: (TextIO.instream, TextIO.outstream) Unix.proc =
    Unix.execute(CommandLine.name(), ["--error-exit"]);
val () = TextIO.output(Unix.textOutstreamOf proc, script);
val () = TextIO.closeOut(Unix.textOutstreamOf proc);
val output = TextIO.inputAll(Unix.textInstreamOf proc);
val ok = OS.Process.isSuccess(Unix.reap proc) andalso String.isSubstring "f returned 3000000\n" output;
val () = OS.FileSys.remove saveFile handle OS.SysErr _ => ();
if ok then () else (print output; raise Fail "returning from an RTS call that collected failed");
