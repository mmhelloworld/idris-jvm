module Main

-- Generated at compile time by `--jvm-ffi-import`. Every member used here is inherited: the
-- class named in the call does not declare it.
import Java.Util

main : IO ()
main = do
  -- LinkedHashMap declares neither put, size nor toString. `put` comes from HashMap with its
  -- type parameters carried over (k, v), and keeps the null-safety of java.util.Map's `put`.
  m <- the (IO (LinkedHashMap String Int)) LinkedHashMap.new
  Nothing <- LinkedHashMap.put m "one" 1
    | Just _ => putStrLn "unexpected previous value"
  Just previous <- LinkedHashMap.put m "one" 2
    | Nothing => putStrLn "unexpected miss"
  printLn previous
  printLn !(LinkedHashMap.size m)
  putStrLn !(m.toString)

  -- An interface inherits from its superinterfaces and from Object: List.removeIf is declared
  -- by Collection, and List.toString by Object (called through the interface).
  xs <- the (IO (ArrayList String)) ArrayList.new
  for_ ["a", "b", "c"] $ \x => ArrayList.add xs x
  let list = the (Java.Util.List String) (subtyping xs)
  printLn !(List.removeIf list (== "b"))
  putStrLn !(List.toString list)
