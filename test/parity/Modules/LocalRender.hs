module Modules.LocalRender (Item(..)) where

import Modules.Render (Render(render))

data Item = Item Int

instance Render Item where
  render (Item n) = show (n + 1)
