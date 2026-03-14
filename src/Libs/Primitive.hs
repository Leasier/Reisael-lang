module Libs.Primitive (primitives) where

import Compiler.Definitions

primAdd :: PrimBody
primAdd [a, b] = Right $ a + b

primSub :: PrimBody
primSub [a, b] = Right $ a - b

primMul :: PrimBody
primMul [a, b] = Right $ a * b

primDiv :: PrimBody
primDiv [_, 0] = Left "Runtime error: attempt to divide by zero."
primDiv [a, b] = Right $ a `div` b

primMod :: PrimBody
primMod [_, 0] = Left "Runtime error: attempt to divide by zero."
primMod [a, b] = Right $ a `mod` b

primLess :: PrimBody
primLess [a, b] = (Right . boolToTag) $ a < b

primLessEqual :: PrimBody
primLessEqual [a, b] = (Right . boolToTag) $ a <= b

primGreater :: PrimBody
primGreater [a, b] = (Right . boolToTag) $ a > b

primGreaterEqual :: PrimBody
primGreaterEqual [a, b] = (Right . boolToTag) $ a >= b

primEqual :: PrimBody
primEqual [a, b] = (Right . boolToTag) $ a == b

primNotEqual :: PrimBody
primNotEqual [a, b] = (Right . boolToTag) $ a /= b

primitives :: GMPrims
primitives = [
  -- Arithmetic operands.
  Prim "+" 2 primAdd IntVal, Prim "-" 2 primSub IntVal,
  Prim "*" 2 primMul IntVal, Prim "/" 2 primDiv IntVal,
  Prim "%" 2 primMod IntVal,

  -- Comparison operands.
  Prim "<" 2 primLess BoolVal, Prim "<=" 2 primLessEqual BoolVal,
  Prim ">" 2 primGreater BoolVal, Prim ">=" 2 primGreaterEqual BoolVal,
  Prim "==" 2 primEqual BoolVal, Prim "!=" 2 primNotEqual BoolVal
  ]
