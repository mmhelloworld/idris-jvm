module NoImport

import Java.Util.ArrayList

main : IO ()
main = do
  xs <- the (IO (ArrayList String)) ArrayList.new
  printLn !(xs.size)
  putStrLn ("foobar".substring 1 4)
