{-|
Module      : Parsing
Description : Parser from String to Formula Representation

Module containing the functions and types for a parser
which can convert a String into an equivalent 
propositional logic formula.

Code from the Studres Example, marked as such.

Adapted from CS2006 ExpressionQuest code.
-}
module Parsing where

import FormulaADT
import Formula
import Control.Applicative hiding (many)
import Control.Monad
import Data.Char
import Data.Int (Int)
import Data.String.Utils
import Control.Exception
import Control.Monad.IO.Class
import Data.Maybe
import Data.List
import Prelude

infixr 5 |||


-- | Parsing type from Studres
newtype Parser a = P (String -> [(a, String)])

instance Functor Parser where
  fmap f p = do
    p' <- p
    return (f p')

instance Applicative Parser where
  pure v = P (\inp -> [(v, inp)])
  f <*> a = do
    f' <- f
    a' <- a
    return (f' a')

instance Monad Parser where
  return = pure
  p >>= f =
    P
      ( \inp -> case parser p inp of
          [] -> []
          [(v, out)] -> parser (f v) out
      )

instance Alternative Parser where
  empty = mzero
  p <|> q = p ||| q

instance MonadPlus Parser where
  mzero = P (const [])
  p `mplus` q =
    P
      ( \inp -> case parser p inp of
          [] -> parser q inp
          [(v, out)] -> [(v, out)]
      )

-- | Parser which always fails (from Studres)
failure :: Parser a
failure = mzero

-- | Parser which always returns the first Char (Studres)
item :: Parser Char
item =
  P
    ( \inp -> case inp of
        [] -> []
        (x : xs) -> [(x, xs)]
    )

-- | parser function for applying a Parser (Studres)
parser :: Parser a -> String -> [(a, String)]
parser (P p) = p

-- Choice

-- | Function to choose between Parsers (Studres)
(|||) :: Parser a -> Parser a -> Parser a
p ||| q = p `mplus` q

-- Derived primitives
------------------

-- | Parser to check if a charachter satisfies a supplied function (Studres)
sat :: (Char -> Bool) -> Parser Char
sat p = do
  x <- item
  if p x then return x else failure

-- | Parser which accepts digits (Studres)
digit :: Parser Char
digit = sat isDigit

-- | Parser which accepts lower case Chars (Studres)
lower :: Parser Char
lower = sat isLower

-- | Parser which accepts upper case Chars (Studres)
upper :: Parser Char
upper = sat isUpper

-- | Parser which accepts Chars which belong to the alphabet (Studres)
letter :: Parser Char
letter = sat isAlpha

-- | Parser which accepts alphanumeric Chars (Studres)
alphanum :: Parser Char
alphanum = sat isAlphaNum

-- | Parser which accepts Chars equal to one which is supplied (Studre) 
char :: Char -> Parser Char
char x = sat (== x)

-- | Parser which accepts Strings of Chars (Studres)
string :: String -> Parser String
string [] = return []
string (x : xs) = do
  char x
  string xs
  return (x : xs)

-- | Parser which accepts many of a type accepted by a parser (Studres)
many :: Parser a -> Parser [a]
many p = many1 p ||| return []

-- | Alternate Parser which accepts many of a type accepted by a parser (Studres)
many1 :: Parser a -> Parser [a]
many1 p = do
  v <- p
  vs <- many p
  return (v : vs)

-- | Parser which accepts natural numbers (Studres)
nat :: Parser Integer
nat = do
  xs <- many1 digit
  return (read xs)

-- | Parser which accepts Integers (Studres)
int :: Parser Integer
int =
  do
    char '-'
    n <- nat
    return (-n)
    ||| nat

-- | Parser which returns an empty tuple when it finds a space (Studres)
space :: Parser ()
space = do
  many (sat isSpace)
  return ()

-- Ignoring spacing

-- | Parser which ignores a space on either side of an 
--  input to be processed by a different parser (Studres)
token :: Parser a -> Parser a
token p = do
  space
  v <- p
  space
  return v

-- | Parser for natural numbers ignoring spaces (Studres)
natural :: Parser Integer
natural = token nat

-- | Parser for integer numbers ignoring spaces (Studres)
integer :: Parser Integer
integer = token int

-- | Parser to match an exact Char (Studres)
symbol :: String -> Parser String
symbol xs = token (string xs)

-- | Chainl1 Combinator based on Hutton, Meijer "Monadic Parsing in Haskell"
chainl1 :: Parser a -> Parser (a -> a -> a) -> Parser a
chainl1 p op = do a <- p
                  rest a
                 where
                  rest a = do f <- op
                              b <- p
                              rest (f a b)
                          ||| return a

-- | Mostly working parser for a formula
form :: Parser Formula -- ^ The formula wrapped in Parser type
form = do symbol "!"
          f <- conj
          return (Neg f)
        ||| do conj 

-- | Mostly working parser for a conjunction connective
conj :: Parser Formula -- ^ The expression wrapped in Parser type
conj = disj `chainl1` (do symbol "&&"
                          return (BinaryConective Con))

-- | Parser for a disjunction connective
disj :: Parser Formula -- ^ The expression wrapped in Parser type
disj = impl `chainl1` (do symbol "||"
                          return (BinaryConective Dis)
                       ||| do symbol "^"
                              return (BinaryConective Xor))

-- | Parser for the material conditional connective
impl :: Parser Formula -- ^ The expression wrapped in Parser type
impl = bicon `chainl1` (do symbol "->"
                           return (BinaryConective Imp))

-- | Parser for the material biconditional connective
bicon :: Parser Formula -- ^ The expression wrapped in Parser type
bicon = lit `chainl1` (do symbol "<->"
                          return (BinaryConective Bic))

-- | Parser for a factor
lit :: Parser Formula -- ^ The expression wrapped in Parser type
lit = do l <- alphanum
         if not (isUpper l) then 
            return (Atm (Error ["Invalid Literal " ++ show l ++ " Supplied"]))  
         else return (Atm (Contains l))
        ||| do symbol "("
               e <- form
               symbol ")"
               return e
        ||| do form


-- | Function to parse an expression from a string to an Expr using a provided parser.
evalParse :: String -- ^ The String to be Parsed
          ->  Formula  -- ^ The Expression Generated by the Expression
evalParse xs = case parser form xs of
                    [(n,[])]    -> n
                    [(n,out)]   -> Atm (Error ["Unexpected Char(s): '" ++ out ++ "'"])
                    []          -> Atm (Error ["Unexpected Char: " ++ show (head xs)])





