module Kernel.Elaborate.Internal.TypeUtil
  ( inlineType,
    lookupDataInfoFullOrError,
    instantiateConsInfoList,
    reduceWeakType,
  )
where

import App.App (App)
import App.Run (raiseCritical, raiseError)
import Control.Comonad.Cofree
import Control.Monad
import Control.Monad.IO.Class (liftIO)
import Kernel.Common.Handle.Global.Data qualified as Data
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Handle.Global.WeakTypeDef qualified as WeakTypeDef
import Kernel.Elaborate.Handle
import Kernel.Elaborate.Inline qualified as Inline
import Kernel.Elaborate.Internal.Handle.Hole qualified as Hole
import Kernel.Elaborate.TypeHoleSubst qualified as THS
import Language.Common.Binder
import Language.Common.DataInfo qualified as DI
import Language.Common.DefiniteDescription qualified as DD
import Language.Term.Subst qualified as TmSubst
import Language.Term.Term qualified as TM
import Language.WeakTerm.Subst qualified as WeakSubst
import Language.WeakTerm.WeakTerm qualified as WT
import Logger.Hint

inlineType :: Handle -> Hint -> TM.Type -> App TM.Type
inlineType h m t = do
  env <- liftIO $ inlineEnv h
  inlineHandle <- liftIO $ Inline.new env m False
  Inline.inlineType inlineHandle t

lookupDataInfoFullOrError :: Handle -> Hint -> DD.DefiniteDescription -> App (DI.DataInfo (BinderF TM.Type))
lookupDataInfoFullOrError h m dataName = do
  dataInfoOrNone <- liftIO $ Data.lookup (dataHandle h) dataName
  case dataInfoOrNone of
    Just dataInfo ->
      return dataInfo
    Nothing ->
      raiseError m $
        "could not find the layout of the type `"
          <> ModulePath.renderDD (modulePathMap h) dataName
          <> "`"

instantiateConsInfoList ::
  Handle ->
  Hint ->
  DD.DefiniteDescription ->
  [TM.Type] ->
  App [DI.ConsInfo (BinderF TM.Type)]
instantiateConsInfoList h m dataName dataArgs = do
  dataInfo <- lookupDataInfoFullOrError h m dataName
  let dataParams = DI.dataParams dataInfo
  if length dataParams == length dataArgs
    then do
      let sub = TmSubst.makeTypeSubst (map getBinderIdent dataParams) dataArgs
      forM (DI.consInfoList dataInfo) $ \consInfo -> do
        let consImpParams = DI.consImpParams consInfo
        (consImpParams', sub') <- liftIO $ TmSubst.refreshTypeBinders (termSubstHandle h) sub consImpParams
        consParams' <- liftIO $ substConsParams h sub' (DI.consParams consInfo)
        return consInfo {DI.consImpParams = consImpParams', DI.consParams = consParams'}
    else
      raiseCritical m $
        "Could not instantiate the constructors of `" <> DD.reify dataName <> "` due to arity mismatch"

substConsParams :: Handle -> TmSubst.TypeSubst -> [BinderF TM.Type] -> IO [BinderF TM.Type]
substConsParams h sub consParams =
  forM consParams $ \(m, k, x, t) -> do
    t' <- TmSubst.substType (termSubstHandle h) sub t
    return (m, k, x, t')

reduceWeakType :: Handle -> WT.WeakType -> App WT.WeakType
reduceWeakType h t = do
  holeSubst <- liftIO $ Hole.getTypeSubst (holeHandle h)
  reduceWeakTypeWithin h holeSubst (reductionLimit h) t

reduceWeakTypeWithin :: Handle -> THS.TypeHoleSubst -> Int -> WT.WeakType -> App WT.WeakType
reduceWeakTypeWithin h holeSubst budget t = do
  case t of
    m :< WT.TypeHole holeID args -> do
      case THS.lookup holeID holeSubst of
        Nothing ->
          return t
        Just (xs, body)
          | length xs == length args -> do
              ensureUnfoldingBudget h m budget
              let sub = WeakSubst.makeTypeSubst xs args
              body' <- liftIO $ WeakSubst.substType (substHandle h) sub body
              reduceWeakTypeWithin h holeSubst (budget - 1) body'
          | otherwise ->
              raiseError m "Arity mismatch"
    m :< WT.TyApp headType args -> do
      headType' <- reduceWeakTypeWithin h holeSubst budget headType
      case headType' of
        _ :< WT.TyVarGlobal _ name -> do
          mDef <- liftIO $ WeakTypeDef.lookup (weakTypeDefHandle h) name
          case mDef of
            Just def
              | length args == length (WeakTypeDef.typeDefParams def) -> do
                  ensureUnfoldingBudget h m budget
                  let sub = WeakSubst.makeTypeSubst (map getBinderIdent (WeakTypeDef.typeDefParams def)) args
                  body' <- liftIO $ WeakSubst.substType (substHandle h) sub (WeakTypeDef.typeDefBody def)
                  reduceWeakTypeWithin h holeSubst (budget - 1) body'
            _ ->
              return $ m :< WT.TyApp headType' args
        _ ->
          return $ m :< WT.TyApp headType' args
    m :< WT.BoxNoema tInner -> do
      tInner' <- reduceWeakTypeWithin h holeSubst budget tInner
      return $ m :< WT.BoxNoema tInner'
    _ ->
      return t
