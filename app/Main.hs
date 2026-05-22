{-|
Module      : Main
Description : Main.hs for Propositional Logic Utility
Author      : Joss Bedborough    

Currently contains the UI, decomposed later.
-}

module Main where
import System.Console.Haskeline
import Parsing
import Data.String.Utils

-- | Main Function, contains the 
main :: IO ()
main = do
  putStrLn ("Welcome to jfxbed's Propositional Logic Utility!")
  runInputT defaultSettings loop
    where
        loop :: InputT IO ()
        loop = do
            minput <- getInputLine "> "
            case minput of
                Nothing -> return ()
                Just ":q" -> return ()
                Just ":h" -> do outputStrLn helpStr
                                loop
                Just (':' : 'p' : 'a' : 'r' : 's' : 'e' : ' ' : x) -> do outputStrLn $ show $ evalParse $ strip x
                                                                         loop

                Just input -> do outputStrLn $ "Unexpected Input: " ++ input
                                 loop

helpStr :: String
helpStr =   "\
  \Propositional Logic Utility\n\
  \\n\
  \:h         - Print this help message\n\
  \:q         - Quit the utility\n\
  \:parse     - Parse a new Expression\n\
  \:tt <form> - Create an ASCII Truth Table from a provided expression\n\
  \:f         - Print an input formatting help message\n\
 \"