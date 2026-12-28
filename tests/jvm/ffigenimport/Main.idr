module Main

-- No `jvmimports` and no `--jvm-ffi-import`: importing a class by name is what requests its
-- bindings. Each import below is not an Idris module but a class on the JVM classpath.
import Data.List
import Java.Util.ArrayList
import Java.Lang.String
import Java.Util.Base64
-- A nested class is imported under the name its namespace has: java/util/Base64$Encoder.
import Java.Util.Base64_Encoder

main : IO ()
main = do
  xs <- the (IO (ArrayList String)) ArrayList.new
  _ <- xs.add "pear"
  _ <- ArrayList.add xs "fig"
  printLn !(xs.size)
  putStrLn !(xs.toString)

  -- java.lang.String is the Idris String, so its methods take one as the receiver.
  putStrLn ("foobar".substring 1 4)
  printLn "foobar".length

  enc <- Base64.getEncoder
  bare <- enc.withoutPadding
  printLn !(Base64_Encoder.equals bare enc)

  -- Idris modules are untouched by the lookup.
  printLn (sort [3, 1, 2])
