#!/usr/bin/env python3
"""Generate deterministic, self-contained structural differential test cases."""

from pathlib import Path
import random


SEED = 20261129
COUNT = 18
OUT = Path(__file__).resolve().parent / "generated"


def expression(rng: random.Random, depth: int) -> str:
    if depth == 0:
        value = rng.randint(-9, 12)
        return f"({value})" if value < 0 else str(value)
    left = expression(rng, depth - 1)
    right = expression(rng, depth - 1)
    op = rng.choice(["+", "-", "*"])
    return f"({left} {op} {right})"


def tree(rng: random.Random, depth: int) -> str:
    if depth == 0:
        return "Tip"
    if depth == 1 and rng.randrange(4) == 0:
        return "Tip"
    return f"(Fork {tree(rng, depth - 1)} ({rng.randint(-20, 30)}) {tree(rng, depth - 1)})"


def module_source(index: int, rng: random.Random) -> str:
    name = f"Structural{index:03d}"
    k = rng.randint(-5, 7)
    n = rng.randint(2, 9)
    mult = rng.randint(2, 4)
    add = rng.randint(-4, 6)
    start = rng.randint(0, 5)
    lo = rng.randint(-3, 3)
    step = rng.randint(1, 4)
    hi = lo + step * rng.randint(4, 9)
    width = rng.randint(2, 4)
    height = rng.randint(2, 4)
    parity = rng.randrange(2)
    expr = expression(rng, 2 + index % 3)
    sample = tree(rng, 2 + index % 3)
    return f"""module {name} where

data Tree = Tip | Fork Tree Int Tree

k = {k}
n = {n}
sample = {sample}

sumTree Tip = 0
sumTree (Fork left value right) = sumTree left + value + sumTree right

runTwice f x = f (f x)

local x = y + y
  where y = x * k + n

main = do
  print {expr}
  print (k + 2 * n - 3)
  print (sumTree sample)
  print (runTwice (\\x -> x * {mult} + ({add})) {start})
  print (map (\\x -> (x + k) * (x - k)) [{lo},{lo + step}..{hi}])
  print (foldr (+) 0 [x * y | x <- [1..{width}], y <- [1..{height}], (x + y) `mod` 2 == {parity}])
  print (local n)
  print (case sample of
           Tip -> -1
           Fork _ value _ -> value)
"""


def main() -> None:
    OUT.mkdir(parents=True, exist_ok=True)
    for old in OUT.glob("Structural*.hs"):
        old.unlink()
    rng = random.Random(SEED)
    for index in range(1, COUNT + 1):
        source = module_source(index, rng)
        (OUT / f"Structural{index:03d}.hs").write_text(source, encoding="utf-8")
    print(f"generated {COUNT} cases in {OUT}")


if __name__ == "__main__":
    main()
