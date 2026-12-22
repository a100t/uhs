module ImportedInstance where

import Modules.LocalRender
import Modules.Render

main = do
  putStrLn (renderList [Item 1,Item 2])
  putStrLn (decorated (Box (Item 6)))
  putStrLn (render (Red,Item 9))
