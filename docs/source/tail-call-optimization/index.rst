.. _tail-call-optimization-overview:

########
Overview
########

Idris JVM backend optimizes tail recursion, both self and mutual tail calls, so that they don't overflow the stack:

* Self tail calls are eliminated using JVM's ``GOTO``: the function becomes a loop.
* Two functions that call each other in tail position are fused into one function, which is then a loop as well.
* Larger groups of mutually tail-recursive functions call each other directly for a bounded number of calls and
  continue on a trampoline after that, so short chains run at the speed of ordinary method calls and long chains
  still don't grow the stack.

Here we will see examples for each of those cases and how they are compiled into JVM bytecode.
