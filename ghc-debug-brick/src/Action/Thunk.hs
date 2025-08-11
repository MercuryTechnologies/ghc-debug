{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE OverloadedStrings #-}
module Action.Thunk where

import Brick
import Control.Monad (forM)
import qualified Data.List as List
import qualified Data.Map as M
import Data.Ord (comparing)
import Data.Text (pack)
import Lens.Micro.Platform

import GHC.Debug.IOTree
import GHC.Debug.Lib
import GHC.Debug.Profile.Types
import Lib as GD
import Model
import Render.Closure
import Render.Utils
import UI.Async

data ThunkLine =
            ThunkLine (Maybe SourceInformation) Count Sample
          | ThunkClosureLine ClosureDetails

thunkAnalysisAction :: Debuggee -> EventM n OperationalState ()
thunkAnalysisAction dbg = do
  -- TODO: Does not honour search limit at all
  asyncAction "Counting thunks"  (thunkAnalysis dbg) $ \res -> do
    os <- get
    let top_closure = Prelude.reverse [ ThunkLine k (cscount v) (sample v) | (k, v) <- (List.sortBy (comparing (cscount . snd)) (M.toList res))]

        g_children _ (ThunkLine _ _ smp) = do
          cs' <- run dbg $ forM (getSamples smp) $ \c -> do
            c' <- GD.dereferenceClosure c
            return $ ListFullClosure $ Closure c c'
          children' <- traverse (traverse (fillListItem dbg)) $ zipWith (\n c -> (show @Int n, c)) [0..] cs'
          mapM (\(lbl, child) -> ThunkClosureLine <$> getClosureDetails dbg (pack lbl) child) children'
        g_children _ (ThunkClosureLine c) = map ThunkClosureLine <$> getChildren dbg c

        renderHeaderPane (ThunkLine sc c _smp) = vBox $
          maybe [txt "NoLoc"] renderSourceInformation sc
          ++ [ strWrap ("Count: " ++ show (getCount c)) ]
        renderHeaderPane (ThunkClosureLine cd) = renderClosureDetails cd

        renderInline (ThunkLine msc (Count c) _smp) =
          [(case msc of
              Just sc -> strLabel (infoPosition sc)
              Nothing -> txtLabel "NoLoc"), txt " ", str (show c) ]
        renderInline (ThunkClosureLine cd) = renderInlineClosureDesc cd


        tree = mkIOTree dbg top_closure g_children renderInline id
    put (os & resetFooter
            & treeMode .~ Searched renderHeaderPane tree
        )
