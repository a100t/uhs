module Characters where

main = do
  print '\0'
  print '\x7f'
  print '\x3bb'
  print "\x3bb\&0\x3bb\&abc"
  print "\SO\&H"
