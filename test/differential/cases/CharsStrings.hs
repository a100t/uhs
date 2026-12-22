module CharsStrings where

import Data.Char (ord, chr)

main = do
  print 'A'
  print '\n'
  print '\t'
  print '\\'
  print "hello"
  print "line 1\nline 2\t\"quoted\"\\"
  print (ord 'A')
  print (ord 'z')
  print (chr 97)
  print (chr 48)
  print ('a' < 'b')
  print ("abc" == "abc")
  print ("abc" /= "abd")
  putStrLn "concat: abc"
  putChar 'x'
  putChar '\n'
  putStr "no-newline"
  putChar '\n'
