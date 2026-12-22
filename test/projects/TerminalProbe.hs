module TerminalProbe where

import System.Console.Isocline

main = withTerm (termWrite "UHS" >> termWriteLn " terminal" >> termFlush)
