module PureScript.Backend.Chez.Frontend.MuBridge
  ( muModuleToCoreFn
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.Tuple (Tuple(..))
import Mu.CoreFn.Types as Mu
import PureScript.Backend.Optimizer.CoreFn as Pbo

-- | Direct 1-to-1 structural bridge from `mu`'s in-memory `Mu.CoreFn.Types.Module`
-- | to PBO's `PureScript.Backend.Optimizer.CoreFn.Module Ann`.
-- | Zero JSON serialization or deserialization on the hot path.
-- |
-- | Chez Scheme is dynamically typed, so `ExprType` / `TypeApp` wrappers are
-- | omitted here (matching upstream CoreFn semantics and avoiding type-DAG
-- | conversion overhead during PBO optimization).
muModuleToCoreFn :: Array Pbo.Comment -> Mu.Module -> Pbo.Module Pbo.Ann
muModuleToCoreFn comments mod =
  let
    modName = convModName mod.moduleName
    span =
      { path: mod.modulePath
      , start: mod.sourceSpan.start
      , end: mod.sourceSpan.end
      }
    imports =
      map (\(Tuple ann mn) -> Pbo.Import (convAnn ann) (convModName mn)) mod.imports
    exports = map Pbo.Ident mod.exports
    reExports =
      Array.concatMap
        (\(Tuple mn names) ->
          let pmn = convModName mn
          in map (\n -> Pbo.ReExport pmn (Pbo.Ident n)) names
        )
        mod.reExports
    decls = map convBind mod.decls
    foreignMap =
      Map.fromFoldable
        (map (\(Tuple _ name) -> Tuple (Pbo.Ident name) Nothing) mod.foreigns)
  in
    Pbo.Module
      { name: modName
      , path: mod.modulePath
      , span
      , imports
      , exports
      , reExports
      , dataDecls: []
      , classDecls: []
      , decls
      , foreign: foreignMap
      , comments
      }

convModName :: Mu.ModuleName -> Pbo.ModuleName
convModName parts = Pbo.ModuleName (String.joinWith "." parts)

convQualified :: forall a. (String -> a) -> Mu.Qualified String -> Pbo.Qualified a
convQualified wrap (Mu.Qualified mbMod name) =
  Pbo.Qualified (map convModName mbMod) (wrap name)

convAnn :: Mu.Ann -> Pbo.Ann
convAnn ann =
  Pbo.Ann
    { span: Pbo.emptySpan
    , meta: map convMeta ann.meta
    , type: Nothing
    , sourceUsage: Nothing
    }

convMeta :: Mu.Meta -> Pbo.Meta
convMeta = case _ of
  Mu.IsConstructor ct fs ->
    Pbo.IsConstructor (convCtorType ct) (map Pbo.Ident fs)
  Mu.IsNewtype -> Pbo.IsNewtype
  Mu.IsTypeClassConstructor -> Pbo.IsTypeClassConstructor
  Mu.IsForeign -> Pbo.IsForeign
  Mu.IsWhere -> Pbo.IsWhere
  Mu.IsSyntheticApp -> Pbo.IsSyntheticApp

convCtorType :: Mu.ConstructorType -> Pbo.ConstructorType
convCtorType = case _ of
  Mu.ProductType -> Pbo.ProductType
  Mu.SumType -> Pbo.SumType

convBind :: Mu.Bind -> Pbo.Bind Pbo.Ann
convBind = case _ of
  Mu.NonRec ann ident expr ->
    Pbo.NonRec (Pbo.Binding (convAnn ann) (Pbo.Ident ident) (convExpr expr))
  Mu.Rec bs ->
    Pbo.Rec
      (map (\b -> Pbo.Binding (convAnn b.ann) (Pbo.Ident b.ident) (convExpr b.expr)) bs)

convExpr :: Mu.Expr -> Pbo.Expr Pbo.Ann
convExpr = go
  where
  go = case _ of
    Mu.Var ann q ->
      Pbo.ExprVar (convAnn ann) (convQualified Pbo.Ident q)
    Mu.Literal ann lit ->
      Pbo.ExprLit (convAnn ann) (convLit go lit)
    Mu.Constructor ann typeName ctorName fields ->
      Pbo.ExprConstructor (convAnn ann) (Pbo.ProperName typeName) (Pbo.Ident ctorName) fields
    Mu.Accessor ann field expr ->
      Pbo.ExprAccessor (convAnn ann) (go expr) field
    Mu.ObjectUpdate ann expr _ upds ->
      Pbo.ExprUpdate (convAnn ann) (go expr)
        (map (\(Tuple k v) -> Pbo.Prop k (go v)) upds)
    Mu.Abs ann param body ->
      Pbo.ExprAbs (convAnn ann) (Pbo.Ident param) (go body)
    Mu.App ann fn arg ->
      Pbo.ExprApp (convAnn ann) (go fn) (go arg)
    Mu.TypeApp _ expr _ ->
      go expr
    Mu.Case ann scs alts ->
      Pbo.ExprCase (convAnn ann) (map go scs) (map convAlt alts)
    Mu.Let ann binds body ->
      Pbo.ExprLet (convAnn ann) (map convBind binds) (go body)

convAlt :: Mu.CaseAlternative -> Pbo.CaseAlternative Pbo.Ann
convAlt (Mu.CaseAlternative binders res) =
  Pbo.CaseAlternative
    (map convBinder binders)
    case res of
      Right expr -> Pbo.Unconditional (convExpr expr)
      Left guards ->
        Pbo.Guarded
          (map (\(Tuple g e) -> Pbo.Guard (convExpr g) (convExpr e)) guards)

convBinder :: Mu.Binder -> Pbo.Binder Pbo.Ann
convBinder = go
  where
  go = case _ of
    Mu.NullBinder ann -> Pbo.BinderNull (convAnn ann)
    Mu.VarBinder ann ident -> Pbo.BinderVar (convAnn ann) (Pbo.Ident ident)
    Mu.NamedBinder ann ident inner ->
      Pbo.BinderNamed (convAnn ann) (Pbo.Ident ident) (go inner)
    Mu.LiteralBinder ann lit ->
      Pbo.BinderLit (convAnn ann) (convLit go lit)
    Mu.ConstructorBinder ann typeName ctorName args ->
      Pbo.BinderConstructor
        (convAnn ann)
        (convQualified Pbo.ProperName typeName)
        (convQualified Pbo.Ident ctorName)
        (map go args)

convLit :: forall a b. (a -> b) -> Mu.Literal a -> Pbo.Literal b
convLit f = case _ of
  Mu.IntLiteral i -> Pbo.LitInt i
  Mu.NumberLiteral n -> Pbo.LitNumber n
  Mu.StringLiteral s -> Pbo.LitString s
  Mu.CharLiteral c -> Pbo.LitChar c
  Mu.BooleanLiteral b -> Pbo.LitBoolean b
  Mu.ArrayLiteral xs -> Pbo.LitArray (map f xs)
  Mu.ObjectLiteral kvs -> Pbo.LitRecord (map (\(Tuple k v) -> Pbo.Prop k (f v)) kvs)
