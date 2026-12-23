.. _tail-call-optimization-self-tail-recursion:

Self tail recursion
===================

This example demonstrates self tail recursion in ``go`` function. This program wouldn't overflow the stack if it is
called with large values like ``50000`` as the recursive call would be essentially turned into a loop in the bytecode.

.. code-block:: idris

    sum : Nat -> Nat
    sum n = go 0 n where
      go : Nat -> Nat -> Nat
      go acc Z = acc
      go acc n@(S k) = go (acc + n) k

    main : IO ()
    main = printLn (sum 50000)

Bytecode
--------
The following bytecode shows how this is compiled into. In the bytecode, the function call in tail position would be
replaced with ``GOTO`` so the function doesn't call itself instead it transfers the control back to the beginning of
the function with updated argument values for next iteration as shown in the last five lines of the bytecode.
``Nat`` values are passed as ``Object`` because they are a ``Long`` while they fit in 64 bits and a ``BigInteger`` otherwise;
``IdrisInteger`` does the arithmetic on either.

.. code-block::

  public static java.lang.Object $n2629$812$go(java.lang.Object, java.lang.Object, java.lang.Object);
    Code:
       0: aload_2
       1: astore_3
       2: iconst_m1
       3: istore        4
       5: aload_3
       6: invokestatic  #63                 // Method io/github/mmhelloworld/idrisjvm/runtime/IdrisInteger.hash:(Ljava/lang/Object;)I
       9: lookupswitch  { // 1
                     0: 28
               default: 47
          }
      28: aload_3
      29: ldc2_w        #52                 // long 0l
      32: invokestatic  #15                 // Method java/lang/Long.valueOf:(J)Ljava/lang/Long;
      35: invokestatic  #67                 // Method io/github/mmhelloworld/idrisjvm/runtime/IdrisInteger.equals:(Ljava/lang/Object;Ljava/lang/Object;)I
      38: ifeq          47
      41: iconst_0
      42: istore        4
      44: goto          47
      47: iload         4
      49: ifeq          55
      52: goto          57
      55: aload_1
      56: areturn
      57: aload_2
      58: ldc2_w        #68                 // long 1l
      61: invokestatic  #15                 // Method java/lang/Long.valueOf:(J)Ljava/lang/Long;
      64: invokestatic  #73                 // Method io/github/mmhelloworld/idrisjvm/runtime/IdrisInteger.subtract:(Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;
      67: astore        5
      69: aload_1
      70: aload_2
      71: invokestatic  #76                 // Method io/github/mmhelloworld/idrisjvm/runtime/IdrisInteger.add:(Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;
      74: astore        6
      76: aload         5
      78: astore        7
      80: aload         6
      82: astore_1
      83: aload         7
      85: astore_2
      86: goto          0

Decompiled Java code
--------------------
The decompiled Java code below shows bit more clearly that the recursive call is eliminated with a loop in the last
`default` block.

.. code-block:: java

  public static Object $n2629$812$go(Object arg$0, Object arg$1, Object arg$2) {
      while(true) {
          int hashCodePosition1 = -1;
          switch (IdrisInteger.hash(arg$2)) {
              case 0:
                  if (IdrisInteger.equals(arg$2, 0L) != 0) {
                      hashCodePosition1 = 0;
                  }
              default:
                  if (hashCodePosition1 == 0) {
                      return arg$1;
                  }

                  Object k = IdrisInteger.subtract(arg$2, 1L);
                  Object tailRecArg2 = IdrisInteger.add(arg$1, arg$2);
                  arg$1 = tailRecArg2;
                  arg$2 = k;
          }
      }
  }
