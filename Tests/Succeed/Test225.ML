(* A function whose handled expression is a loop with no calls keeps its
   return address in X30 on Arm64.  The loop's interrupt check calls the RTS,
   and when that raises Interrupt the handler is entered with X30 set to the
   return address of the RTS call: returning from the handler then jumped
   back into the loop's register mask and died with SIGILL. *)
fun spin n = spin (n + 1) : bool;
fun swallow () = spin 0 handle Interrupt => true;
val body = ref swallow;

val result: bool option ref = ref NONE;
val started = ref false;
fun work () = (started := true; result := SOME (!body ()));
val worker =
    Thread.Thread.fork (work, [Thread.Thread.InterruptState Thread.Thread.InterruptAsynch]);
fun waitFor (p, n) =
    if p () orelse n = 0 then () else (OS.Process.sleep (Time.fromMilliseconds 10); waitFor (p, n - 1));
val () = waitFor (fn () => !started, 1000);
val () = OS.Process.sleep (Time.fromMilliseconds 100);
val () = Thread.Thread.interrupt worker;
val () = waitFor (fn () => isSome (!result), 1000);
if !result = SOME true then () else raise Fail "interrupt swallowed in a loop lost the result";
