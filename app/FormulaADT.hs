{-|
Module      : FormulaADT
Description : Formula type
Author      : Joss Bedborough    

Module containing the Expression, Operator
and Value data types. 

Adapted from CS2006 ExpressionQuest code.
-}
module FormulaADT where
import Data.Bool
import Prelude

-- | Data Type representing a Value
data Atom = Error [String] -- ^ Error Constructor to hold a List of Error Strings 
          | Contains Char  -- ^ Contains Constructor to hold an Atom
    deriving (Eq, Ord)

instance Show Atom where
        show (Contains v) = [v]
        show (Error es) = concatMap show es

-- | Data Type representing a Formula
data Formula = Atm Atom                                 -- ^ Val Constructor for cases were the formula contians only one value
             | BinaryConective BinCon Formula Formula   -- ^ Operation Constructor for cases where the formula is a binary connective
             | Neg Formula                              -- ^ Operation Constructor for cases where the formula is negated
             | BooleanValuation Bool                    -- ^ Formula Constructor Representing some boolean vlauation
        deriving (Eq, Ord)

instance Show Formula where
        show (Atm v) = show v
        show (Neg (Atm a)) = "¬" ++ show a
        show (Neg a) = "¬(" ++ show a ++ ")"
        show (BinaryConective a b c) = "(" ++ show b ++ show a ++ show c ++ ")"
        show (BooleanValuation True) = "⊤"
        show (BooleanValuation False) = "⊥"

-- | Algabraic Data Type representing an Operator
data BinCon = Con -- ^ Represents Conjunction 
            | Dis -- ^ Represents Disjunction
            | Imp -- ^ Represents Matrial Implication
            | Bic -- ^ Represents Material Binconditional
            | Xor -- ^ Represents Exclusive Or
    deriving (Eq, Ord)

instance Show BinCon where
        show op | op == Con = "∧"
                | op == Dis = "∨"
                | op == Imp = "→"
                | op == Bic = "↔"
                | op == Xor = "⊻"

