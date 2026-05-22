{-|
Module      : Formula
Description : Proposittional Logic Formula Helper Functions
Author      : Joss Bedborough

-}
module Formula where
import FormulaADT

-- Code To Convert any Formula to CNF
-- Strategy:
-- Eliminate, XOR, <->, ->
-- Move Negation Inwards
-- Distribute || over &&
-- Clean Up 1s and 0s

toCNF :: Formula -> Formula
toCNF x = distribute $ negInwards $ eliminate x
             

-- | Function to Eliminate, XOR, <->, ->
eliminate :: Formula -- ^ The Input Formula 
          -> Formula -- ^ The formula without XOR, <->, ->
eliminate (BinaryConective Imp a b) = BinaryConective Dis (Neg $ eliminate a) (eliminate b)
eliminate (BinaryConective Bic a b) = BinaryConective Dis (BinaryConective Con (eliminate a) (eliminate b)) (BinaryConective Con (Neg $ eliminate a) (Neg $ eliminate b))
eliminate (BinaryConective Xor a b) = BinaryConective Dis (BinaryConective Con (eliminate a) (Neg $ eliminate b)) (BinaryConective Con (Neg $ eliminate a) (eliminate b))
eliminate (BinaryConective x a b) = BinaryConective x (eliminate a) (eliminate b)
eliminate (Neg a) = Neg $ eliminate a
eliminate x = x

-- | Move Negation Inwards
negInwards :: Formula -- ^ The Input Formula 
           -> Formula -- ^ The formula with negation moved inwards
negInwards (Neg (BinaryConective Con a b)) = negInwards (BinaryConective Dis (negInwards $ Neg a) (negInwards $ Neg b))
negInwards (Neg (BinaryConective Dis a b)) = negInwards (BinaryConective Con (negInwards $ Neg a) (negInwards $ Neg b))
negInwards (Neg (Neg a)) = negInwards a
negInwards (BinaryConective x a b) = BinaryConective x (negInwards a) (negInwards b)
negInwards (Neg a) = Neg $ negInwards a
negInwards x = x 

-- | Distribute || over &&
distribute :: Formula -- ^ The Input Formula  
           -> Formula -- ^ The formula with distribution complete
distribute (BinaryConective Dis a (BinaryConective Con b c)) = distribute $ BinaryConective Con (BinaryConective Dis a b) (BinaryConective Dis a c)
distribute (BinaryConective x a b) = BinaryConective x (distribute a) (distribute b)
distribute (Neg a) = Neg $ distribute a
distribute x = x