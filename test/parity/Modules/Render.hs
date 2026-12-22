module Modules.Render (Render(..), Label(..), Box(..), decorated) where

class Render a where
  render :: a -> String
  renderList :: [a] -> String
  renderList xs = "[" ++ concatMap render xs ++ "]"

data Label = Red | Blue
data Box a = Box a

decorated :: Render a => a -> String
decorated x = "{" ++ render x ++ "}"

instance Render Label where
  render Red = "R"
  render Blue = "B"

instance Render Char where
  render c = [c]
  renderList s = "'" ++ s ++ "'"

instance Render () where
  render () = "()"

instance Render a => Render [a] where
  render = renderList

instance Render a => Render (Box a) where
  render (Box x) = "<" ++ render x ++ ">"

instance (Render b, Render a) => Render (a,b) where
  render (a,b) = "(" ++ render a ++ "," ++ render b ++ ")"
