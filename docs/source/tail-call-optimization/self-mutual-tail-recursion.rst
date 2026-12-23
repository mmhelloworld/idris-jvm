.. _tail-call-optimization-self-mutual-tail-recursion:

Self and Mutually Tail Recursive Functions
==========================================
A function can be both self and mutually tail recursive and both of the optimizations shown above would be applied in
that case.

Consider this Idris function, for example, where it calls itself as well as another function which calls back:

.. code-block:: idris

  mutual
    isEven : Nat -> Bool
    isEven Z = True
    isEven (S k) = isOdd k

    isOdd : Nat -> Bool
    isOdd Z = False
    isOdd (S (S k)) = isOdd k
    isOdd (S k) = isEven k

Decompiled Java code
--------------------
``isEven`` and ``isOdd`` are a pair, so ``isEven`` is fused into ``isOdd`` and every tail call of the two functions
ends up as an iteration of one loop, as we can see in the following decompiled code. The first assignment to ``arg``
is the self tail call of ``isOdd``. The second one, of ``$fused0$k$0``, is the call of ``isEven`` and its call back to
``isOdd`` together.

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
                      Object e = IdrisInteger.subtract(arg, 1L);
                      int hashCodePosition3 = -1;
                      switch (IdrisInteger.hash(e)) {
                          case 0:
                              if (IdrisInteger.equals(e, 0L) != 0) {
                                  hashCodePosition3 = 0;
                              }
                          default:
                              if (hashCodePosition3 != 0) {
                                  Object k = IdrisInteger.subtract(e, 1L);
                                  arg = k;
                                  continue;
                              }

                              int hashCodePosition5 = -1;
                              switch (IdrisInteger.hash(e)) {
                                  case 0:
                                      if (IdrisInteger.equals(e, 0L) != 0) {
                                          hashCodePosition5 = 0;
                                      }
                                  default:
                                      if (hashCodePosition5 != 0) {
                                          Object $fused0$k$0 = IdrisInteger.subtract(e, 1L);
                                          arg = $fused0$k$0;
                                          continue;
                                      }

                                      return 1;
                              }
                      }
                  }

                  return 0;
          }
      }
  }

In a group of three or more functions, a self tail call is a loop in the same way and the calls to the other functions
are the bounded direct calls shown in :ref:`tail-call-optimization-mutual-tail-recursion`.
