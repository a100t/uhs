-- Abstract syntax tree for the source language.

module Uhs.Ast where

import Uhs.SrcLoc

type ModuleName = String
type QName = [String]       -- path + leaf; ["Prelude","map"], ["x"]

data HsModule = HsModule Span (Maybe ModuleName) [HsExport] [HsImport] [HsDecl]

data HsExport
  = HsExportEmpty
  | HsExportModule Span ModuleName
  | HsExportVar Span String
  | HsExportCon Span String (Maybe [Maybe String])
    -- Nothing: abstract; Just [Nothing]: (..); otherwise selected members.

instance Show HsExport where
  show _ = "export"

data HsImport = HsImport Span Bool ModuleName (Maybe ModuleName) ImpSpec

data ImpSpec = ImpAll | ImpList [ImpSub] | ImpHiding [ImpSub]

-- | Imported item: plain name, or (..), or (list).
data ImpSub = ImpSubName String | ImpSubAll String | ImpSubSome String [String]

data HsDecl
  = HsTypeDecl Span String [String] HsType
  | HsDataDecl Span (Maybe HsContext) String [String] [HsConDecl] [HsType]
  | HsNewtypeDecl Span (Maybe HsContext) String [String] HsConDecl [HsType]
  | HsTypeSig Span [String] (Maybe HsContext) HsType
  | HsFunBind Span [HsMatch]
  | HsPatBind Span HsPat HsRhs
  | HsInfixDecl Span String Int [String]
  | HsClassDecl Span (Maybe HsContext) String [String] [HsDecl]
  | HsInstDecl Span (Maybe HsContext) HsType [HsDecl]
  | HsDerivingDecl Span (Maybe HsContext) HsType
  | HsForeignImport Span String String String HsType -- convention, symbol, binder, type
  | HsForeignExport Span String String HsType
  | HsDefaultDecl Span [HsType]

data HsConDecl
  = HsConDecl Span String [HsType]
  | HsRecConDecl Span String [(String, HsType)]

data HsMatch = HsMatch Span String [HsPat] HsRhs

data HsRhs
  = HsUnRhs HsExpr [HsDecl]
  | HsGuardRhs Span [(Span, HsExpr, HsExpr)] [HsDecl]
  | HsTrialRhs Span HsExpr [HsDecl] -- [] falls through; [x] succeeds lazily

data HsContext = HsContext [HsType]

data HsType
  = HTVar Span String
  | HTCon Span String
  | HTApp Span HsType HsType
  | HTFun Span HsType HsType
  | HTTuple Span [HsType]
  | HTList Span HsType
  | HTStrict Span HsType

data HsExpr
  = HsVar Span QName
  | HsCon Span QName
  | HsIntLit Span Int
  | HsCharLit Span Char
  | HsStrLit Span String
  | HsFloatLit Span String
  | HsApp Span HsExpr HsExpr
  | HsRecord Span HsExpr [(String,HsExpr)] Bool
  | HsInfixApp Span HsExpr QName HsExpr   -- after fixity resolution
  | HsOpChain Span HsExpr [(Span, QName, HsExpr)]  -- flat op chain, resolved later
  | HsNegApp Span HsExpr
  | HsLambda Span [HsPat] HsExpr
  | HsLet Span [HsDecl] HsExpr
  | HsIf Span HsExpr HsExpr HsExpr
  | HsCase Span HsExpr [HsAlt]
  | HsDo Span [HsStmt]
  | HsTuple Span [HsExpr]
  | HsList Span [HsExpr]
  | HsEnum Span (Maybe HsExpr) (Maybe HsExpr) (Maybe HsExpr)
  | HsListComp Span HsExpr [HsStmt]
  | HsSectionL Span HsExpr QName
  | HsSectionR Span QName HsExpr
  | HsExprType Span HsExpr HsType

data HsAlt = HsAlt Span HsPat HsRhs [HsDecl]

data HsStmt
  = HsGenStmt Span HsPat HsExpr
  | HsLetStmt Span [HsDecl]
  | HsExprStmt Span HsExpr

data HsPat
  = PVar Span String
  | PCon Span QName [HsPat]
  | PRecord Span QName [(String,HsPat)] Bool
  | PInfix Span HsPat QName HsPat
  | PInfixChain Span HsPat [(Span, QName, HsPat)]  -- flat, resolved later
  | PIntLit Span Int
  | PNegInt Span Int
  | PCharLit Span Char
  | PStrLit Span String
  | PWild Span
  | PTuple Span [HsPat]
  | PList Span [HsPat]
  | PAs Span String HsPat
  | PTilde Span HsPat
  | PBang Span HsPat
