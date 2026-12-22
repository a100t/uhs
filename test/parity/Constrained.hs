module Constrained where

import Modules.Render

renderBoth :: Render a => a -> String
renderBoth x = decorated x ++ renderList [x,x]

main = do
  putStrLn (render [Blue,Red])
  putStrLn (render "hello")
  putStrLn (render (Box (Red, 'k')))
  putStrLn (render [Box Red,Box Blue])
  putStrLn (render ((),[Blue]))
  putStrLn (render [[Red,Blue],[Red]])
  putStrLn (concatMap render [(Blue,'a'),(Red,'b')])
  putStrLn (renderBoth (Box Red))
  putStrLn (renderBoth 'z')
  putStrLn (decorated [(Red,'x')])
