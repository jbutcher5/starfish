{-# LANGUAGE BlockArguments #-}

module Compile where

import AST (AST (..), Type (..), TypeSignature, token2ast, typePropagation)
import Control.Monad.State (State, evalState, get, put)
import Data.Bits ((.&.))
import qualified Data.HashMap.Strict as Map (HashMap, empty, insert, lookup)
import Data.Maybe (fromJust)
import Misc (Result (..), (><))
import Parse (Token (..))

type Environment = Map.HashMap String (Word, Word)

data IR
  = LoadMemory Word Word
  | StringLiteral String
  | LoadRef String
  | GetVarRef String
  | LoadVarRef Word Word
  | LoadVar String
  | LoadImmediate String
  | Deref
  | Var String
  | Enter String
  | Leave
  | ClearArgRegisters
  | LoadArg
  | Call String
  | AsmInline String
  | IfBody1 String
  | IfBody2 String String
  | IfBody3 String
  | If1
  | If2
  | If3
  deriving (Show)

-- Phase 2: AST to IR

ast2ir :: AST -> Result [IR]
ast2ir (ASTFunc fname (_, t) args body) = do
  bodyir <- concat <$> mapM ast2ir body
  Success $ [Enter fname] <> bodyir <> [Leave]
ast2ir (ASTIf _ cond t f) = do
  condir <- ast2ir cond
  tir <- ast2ir t
  fir <- ast2ir f
  Success $ condir ++ [If1] ++ tir ++ [If2] ++ fir ++ [If3]
ast2ir (ASTCCall fname _) = Success [AsmInline $ "extern " ++ fname]
ast2ir (ASTVar name ast t) = do
  (><) [Var name] <$> ast2ir ast
ast2ir (ASTCall fname args sig) = do
  (_, t) <- sig
  let buildParams :: [AST] -> Result [IR]
      buildParams = setupParams . zip t
      setupParams :: [(Type, AST)] -> Result [IR]
      setupParams =
        foldr
          ( \(t, ir) acc -> do
              a <- acc
              x <- ast2ir ir
              actualType <- typePropagation ir

              if t == actualType
                then
                  Success $ a <> x <> [LoadArg]
                else
                  Error $ fname ++ " expected " ++ show t ++ " but got " ++ show actualType
          )
          (Success [])

  x <- buildParams args
  Success $ x <> [Call fname]
ast2ir (ASTIntegral v) = Success [LoadImmediate $ show v]
ast2ir (ASTVarRef ident _) = Success [LoadVar ident]
ast2ir (ASTRef (ASTVarRef ident _)) = Success [GetVarRef ident] -- TODO: Should type be unused?
ast2ir (ASTDeref ast t) = do
  ir <- ast2ir ast
  Success $ ir <> [Deref]
ast2ir (ASTInline asm) = Success [AsmInline asm]
ast2ir (ASTStr s) = Success [StringLiteral s]
ast2ir x = Error $ "ast2ir error in token: " ++ show x