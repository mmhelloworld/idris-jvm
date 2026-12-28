module Main

import Java.Lang.String
import Java.Lang.Math
import Java.Lang.Integer
import Java.Math.BigInteger
import Java.Time.LocalDate
import Java.Util.ArrayList
import Com.Example.Calc
import Com.Example.Calc_Point

-- Methods of immutable JDK classes are plain functions: no IO, no unsafePerformIO.
middle : String -> String
middle s = s.substring 1 4

shout : String -> String
shout s = s.toUpperCase ++ "!"

hypotenuse : Double -> Double -> Double
hypotenuse a b = Math.sqrt (a * a + b * b)

factorial : Int -> BigInteger
factorial n = if n <= 1 then BigInteger.valueOf 1
              else (BigInteger.valueOf (cast n)).multiply (factorial (n - 1))

-- Overloads of a pure method differ in the number of arguments only, so the result type picks one.
answer : Int
answer = parseInt "42" + 1

-- Annotated methods of a project class, and the methods of a class annotated as immutable.
described : Int -> String
described n = Calc.label "n" (Calc.twice n)

main : IO ()
main = do
  putStrLn (middle "foobar")
  putStrLn (shout "pure")
  printLn (hypotenuse 3 4)
  putStrLn (factorial 20).toString
  printLn answer
  putStrLn (described 21)

  p <- Calc_Point.of_ 1 2
  putStrLn (p.plus p).toString
  printLn p.x

  -- JDK classes marked @ValueBased: instance methods are pure, static ones are not (`now`).
  day <- LocalDate.ofEpochDay 19781    -- 2024-02-28
  putStrLn (day.plusDays 2).toString
  printLn day.isLeapYear

  -- A method the build names as pure (--jvm-ffi-pure), here one without arguments.
  putStrLn Calc.version

  -- Still actions: a mutable receiver or argument, or no marker at all.
  xs <- the (IO (ArrayList String)) ArrayList.new
  _ <- xs.add "pear"
  printLn !(xs.size)
  printLn !(Calc.sizeOf xs)
  printLn !Calc.nextCall
  printLn !Calc.nextCall
  -- An Idris String is a CharSequence; that parameter could be mutable, so this is an action.
  printLn !((middle "foobar").contains "oo")
