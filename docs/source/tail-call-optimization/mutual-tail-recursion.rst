.. _tail-call-optimization-mutual-tail-recursion:

Mutual tail recursion
=====================

Two functions: fused into one loop
----------------------------------
The example below shows two functions ``isEven`` and ``isOdd`` calling each other in tail position.

.. code-block:: idris

  mutual
    isEven : Nat -> Bool
    isEven Z = True
    isEven (S k) = isOdd k

    isOdd : Nat -> Bool
    isOdd Z = False
    isOdd (S k) = isEven k

  main : IO ()
  main = printLn (isOdd 100001)

When a group has exactly two functions and one of them is small, the compiler puts the body of the small one in the
place of its tail calls in the other one. The call back then becomes a self tail call, which is compiled into a loop as
described in :ref:`tail-call-optimization-self-tail-recursion`. A function and the ``case`` block that the compiler
lifts out of it are the most common pair of this kind.

In the decompiled code below, ``isEven`` is gone: its body is inside ``isOdd``, where ``$fused0$k$0`` is the ``k`` of
``isEven``, and assigning ``arg`` and continuing the loop is what is left of the two calls. There is no method call
and nothing is allocated for the calls.

.. code-block:: java

  public static int isOdd(Object arg) {
      while(true) {
          int hashCodePosition1 = -1;
          switch (IdrisInteger.hash(arg)) {
              case 0:
                  if (IdrisInteger.equals(arg, 0L) != 0) {
                      hashCodePosition1 = 0;
                  }
              default:
                  if (hashCodePosition1 != 0) {
                      Object k = IdrisInteger.subtract(arg, 1L);
                      int hashCodePosition3 = -1;
                      switch (IdrisInteger.hash(k)) {
                          case 0:
                              if (IdrisInteger.equals(k, 0L) != 0) {
                                  hashCodePosition3 = 0;
                              }
                          default:
                              if (hashCodePosition3 != 0) {
                                  Object $fused0$k$0 = IdrisInteger.subtract(k, 1L);
                                  arg = $fused0$k$0;
                                  continue;
                              }

                              return 1;
                      }
                  }

                  return 0;
          }
      }
  }

Larger groups: direct calls with a bound, then a trampoline
-----------------------------------------------------------
With three or more functions in a group, each tail call is an ordinary method call that also passes a depth counter.
Most chains of mutual tail calls in real programs are short, and those run without any bookkeeping other than the
counter. When the counter reaches 32, the function doesn't call further: it stores its arguments and the index of
the function to continue with in a frame and returns the frame. That unwinds the stack back to a loop, the
trampoline, which calls the function named in the frame with a counter of zero again. So the stack never holds more
than 32 calls of a group however long the chain is.

.. code-block:: idris

  mutual
    remainder0 : Nat -> Nat
    remainder0 Z = 0
    remainder0 (S k) = remainder1 k

    remainder1 : Nat -> Nat
    remainder1 Z = 1
    remainder1 (S k) = remainder2 k

    remainder2 : Nat -> Nat
    remainder2 Z = 2
    remainder2 (S k) = remainder0 k

  main : IO ()
  main = printLn (remainder0 100000)

Decompiled Java code
~~~~~~~~~~~~~~~~~~~~
The compiler generates these methods for the group:

* ``remainder0`` is what other functions call. It starts the chain with a depth of zero and hands the result to the
  loop of the group.
* ``remainder0$tcd1$1``, ``remainder1$tcd1$2`` and ``remainder2$tcd1$3`` are the functions themselves, with the depth
  counter ``$tcDepth$0`` as an additional parameter. The names have the number of the group and the index of the
  function in it. Below the limit a tail call is a plain call with the depth incremented. At the limit the function
  returns a frame from ``Runtime.tcNewFrame`` that has its argument and its own index.
* ``$tcLoop$1`` is the trampoline of the group. As long as it gets a frame it calls ``$tcOpt$1``, and anything else is
  the result. Results are not wrapped, so a chain that ends within the limit allocates nothing for its calls.
* ``$tcOpt$1`` reads the function index and the arguments from the frame and calls that function. ``Runtime.tcRelease``
  gives the frame back to a pool for reuse and returns the depth to start from, zero.

.. code-block:: java

  public static Object remainder0(Object arg) {
      return $tcLoop$1(remainder0$tcd1$1(arg, 0));
  }

  public static Object remainder0$tcd1$1(Object arg, int $tcDepth$0) {
      if ($tcDepth$0 < 32) {
          int hashCodePosition1 = -1;
          switch (IdrisInteger.hash(arg)) {
              case 0:
                  if (IdrisInteger.equals(arg, 0L) != 0) {
                      hashCodePosition1 = 0;
                  }
              default:
                  if (hashCodePosition1 != 0) {
                      Object k = IdrisInteger.subtract(arg, 1L);
                      return remainder1$tcd1$2(k, $tcDepth$0 + 1);
                  } else {
                      return 0L;
                  }
          }
      } else {
          return Runtime.tcSetFn(Runtime.tcSet(Runtime.tcNewFrame(1), 0, arg), 1);
      }
  }

  public static Object $tcOpt$1(Object $a$0) {
      switch (Runtime.tcGetFn($a$0)) {
          case 1:
              Object $tcArg$0 = Runtime.tcGet($a$0, 0);
              return remainder0$tcd1$1($tcArg$0, Runtime.tcRelease($a$0));
          case 2:
              Object $tcArg$0 = Runtime.tcGet($a$0, 0);
              return remainder1$tcd1$2($tcArg$0, Runtime.tcRelease($a$0));
          case 3:
              Object $tcArg$0 = Runtime.tcGet($a$0, 0);
              return remainder2$tcd1$3($tcArg$0, Runtime.tcRelease($a$0));
          default:
              return null;
      }
  }

  public static Object $tcLoop$1(Object $a$0) {
      while(Runtime.tcIsFrame($a$0) != 0) {
          Object tailRecArg0 = $tcOpt$1($a$0);
          $a$0 = tailRecArg0;
      }

      return $a$0;
  }

``remainder1$tcd1$2`` and ``remainder2$tcd1$3`` are the same as ``remainder0$tcd1$1`` apart from the function they
call, the value they return and their index.
