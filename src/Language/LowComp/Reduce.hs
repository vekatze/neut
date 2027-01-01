module Language.LowComp.Reduce
  ( Handle,
    new,
    reduce,
  )
where

import Data.IntMap qualified as IntMap
import Gensym.Handle qualified as Gensym
import Language.Common.CreateSymbol qualified as Gensym
import Language.Common.Ident.Reify qualified as Ident
import Language.LowComp.LowComp qualified as LC
import Language.LowComp.Subst

newtype Handle = Handle
  { gensymHandle :: Gensym.Handle
  }

new :: Gensym.Handle -> Handle
new gensymHandle = do
  Handle {..}

reduce :: Handle -> SubstLowComp -> LC.FinalComp -> IO LC.FinalComp
reduce h sub lowComp = do
  reduce' h sub lowComp

reduce' :: Handle -> SubstLowComp -> LC.FinalComp -> IO LC.FinalComp
reduce' h sub lowComp = do
  case lowComp of
    LC.Return d ->
      return $ LC.Return $ substLowValue sub d
    LC.ReturnVoid ->
      return LC.ReturnVoid
    LC.Let x op cont -> do
      let op' = substOp sub op
      x' <- Gensym.newIdentFromIdent (gensymHandle h) x
      let sub' = IntMap.insert (Ident.toInt x) (LC.VarLocal x') sub
      cont' <- reduce' h sub' cont
      return $ LC.Let x' op' cont'
    LC.Perform op cont -> do
      let op' = substOp sub op
      cont' <- reduce' h sub cont
      return $ LC.Perform op' cont'
    LC.Switch d defaultBranch ces cont -> do
      let d' = substLowValue sub d
      (defaultBranch', ces', cont') <- reduceBranches h sub defaultBranch ces cont
      return $ LC.Switch d' defaultBranch' ces' cont'
    LC.TailCall mustTail d ds -> do
      let d' = substLowValue sub d
      let ds' = map (substLowValue sub) ds
      return $ LC.TailCall mustTail d' ds'
    LC.Unreachable ->
      return LC.Unreachable
    LC.Yield ds -> do
      let ds' = map (substLowValue sub) ds
      return $ LC.Yield ds'

reduceBranches ::
  Handle ->
  SubstLowComp ->
  LC.FinalComp ->
  [(Integer, LC.FinalComp)] ->
  LC.SwitchCont ->
  IO (LC.FinalComp, [(Integer, LC.FinalComp)], LC.SwitchCont)
reduceBranches h sub defaultBranch ces cont = do
  ces' <- mapM (traverse $ reduce' h sub) ces
  defaultBranch' <- reduce' h sub defaultBranch
  cont' <- reduceSwitchCont h sub cont
  return (defaultBranch', ces', cont')

reduceSwitchCont :: Handle -> SubstLowComp -> LC.SwitchCont -> IO LC.SwitchCont
reduceSwitchCont h sub switchCont =
  case switchCont of
    LC.Bind phiList cont -> do
      phiList' <- mapM (\(x, phiType) -> (,phiType) <$> Gensym.newIdentFromIdent (gensymHandle h) x) phiList
      let newSub = IntMap.fromList $ zipWith (\(x, _) (y, _) -> (Ident.toInt x, LC.VarLocal y)) phiList phiList'
      let sub' = IntMap.union newSub sub
      cont' <- reduce' h sub' cont
      return $ LC.Bind phiList' cont'
    LC.Dispatch defaultBranch ces cont -> do
      (defaultBranch', ces', cont') <- reduceBranches h sub defaultBranch ces cont
      return $ LC.Dispatch defaultBranch' ces' cont'
    LC.Forward ->
      return LC.Forward
