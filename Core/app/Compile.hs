{-# LANGUAGE BlockArguments #-}

module Compile where

import AST (AST (..), Type (..), TypeSignature, token2ast, typePropagation)
import Control.Monad.State (State, evalState, get, put)
import Data.Bits ((.&.))
import qualified Data.HashMap.Strict as Map (HashMap, empty, insert, lookup)
import Data.Maybe (fromJust)
import Misc (Operand (..), Result (..), systemV, (><))
import Parse (Token (..))

type Environment = Map.HashMap String (Word, Word)

data IR
  = LoadMemory Word Word
  | StringLiteral String
  | LoadRef String
  | GetVarRef String
  | LoadVarRef Word Word
  | LoadVar String
  | Var String Word Word
  | Enter String Word
  | Leave
  | MovReg Operand Operand
  | AsmCall String
  | AsmInline String
  | IfBody1 String
  | IfBody2 String String
  | IfBody3 String
  | If1
  | If2
  | If3
  deriving (Show)

typeSize :: Type -> Word
typeSize TChar = 1
typeSize TIntegral = 4
typeSize (TPtr _) = 8

updateOffestsS :: ([(Operand, String)], [Type], [IR]) -> State (Word, [IR]) (Word, [IR])
updateOffestsS ((reg, param) : xs, t : ts, ir) = do
  (res, ir') <- get
  let size = typeSize t
      offset = res + size
  put (offset, ir' ++ [MovReg Reg {suffix = "ax", size = size} reg, Var param size offset])
  updateOffestsS (xs, ts, ir)
updateOffestsS ([], [], x : xs) = do
  (res, ir') <- get
  let (offset, x') = case x of
        Var ident size _ -> (res + size, Var ident size $ res + size)
        _ -> (res, x)
  put (offset, ir' ++ [x'])
  updateOffestsS ([], [], xs)
updateOffestsS ([], _, []) = get

-- | updateOffets performs 2 key operations
--
-- 1. Update an AST's variable offsets
-- 2. Calculate the amount of memory to reserve
--
-- It's useful to group these operations together because it can be done in a single pass over a function
updateOffests args t ir = evalState (updateOffestsS (args, t, ir)) (0, [])

next16 b = (0xFFFFFFFFFFFFFFF0 .&. b) + 16

-- Phase 2: AST to IR

ast2ir :: AST -> Result [IR]
ast2ir (ASTFunc fname (_, t) args body) = do
  bodyir <- concat <$> mapM ast2ir body
  let (reserved, bodyir') = updateOffests args t bodyir
  Success $ [Enter fname $ next16 reserved] <> bodyir' <> [Leave]
ast2ir (ASTIf _ cond t f) = do
  condir <- ast2ir cond
  tir <- ast2ir t
  fir <- ast2ir f
  Success $ condir ++ [If1] ++ tir ++ [If2] ++ fir ++ [If3]
ast2ir (ASTCCall fname _) = Success [AsmInline $ "extern " ++ fname]
ast2ir (ASTVar name ast t) = do
  (><) [Var name (typeSize t) 0] <$> ast2ir ast
ast2ir (ASTCall fname args sig) = do
  (_, t) <- sig
  let buildParams :: [AST] -> Result [IR]
      buildParams = setupParams . zip3 systemV t
      setupParams :: [(Operand, Type, AST)] -> Result [IR]
      setupParams =
        foldr
          ( \(Reg {suffix = s, size = _}, t, ir) acc -> do
              a <- acc
              x <- ast2ir ir
              actualType <- typePropagation ir

              let size = typeSize t
                  from = Reg {suffix = "ax", size = size}
                  to = Reg {suffix = s, size = size}

              if t == actualType
                then
                  Success $ a <> x <> [MovReg to from]
                else
                  Error $ fname ++ " expected " ++ show t ++ " but got " ++ show actualType
          )
          (Success [])

  x <- buildParams args
  Success $ x <> [AsmCall fname]
ast2ir (ASTIntegral v) = Success [MovReg Reg {suffix = "ax", size = 8} . Immediate $ show v]
ast2ir (ASTVarRef ident _) = Success [LoadVar ident]
ast2ir (ASTRef (ASTVarRef ident _)) = Success [GetVarRef ident] -- TODO: Should type be unused?
ast2ir (ASTDeref ast t) = do
  ir <- ast2ir ast
  Success $ ir <> [MovReg Reg {suffix = "ax", size = typeSize t} $ Referenced Reg {suffix = "ax", size = 8}]
ast2ir (ASTInline asm) = Success [AsmInline asm]
ast2ir (ASTStr s) = Success [StringLiteral s]
ast2ir x = Error $ "ast2ir error in token: " ++ show x