
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE OverloadedStrings #-}
module Action.Strings where

import Brick
import Control.Monad (forM)
import qualified Data.List as List
import Data.Ord (comparing)
import Lens.Micro.Platform
import Data.Text (pack)
import qualified Data.Map as M
import qualified Data.Set as S

import Lib as GD
import Model
import Render.Utils
import Render.Closure
import UI.Async
import Action.ArrWords
import GHC.Debug.IOTree
import GHC.Debug.Lib

stringsAction :: Debuggee -> EventM n OperationalState ()
stringsAction dbg = do
  -- TODO: Does not honour search limit at all
  asyncAction "Counting strings" (stringsAnalysis Nothing dbg) $ \res -> do
    os <- get
    let sorted_res = maybe id take (_resultSize os) $ Prelude.reverse [(k, S.toList v ) | (k, v) <- (List.sortBy (comparing (S.size . snd)) (M.toList res))]

        top_closure = [CountLine k (length k) (length v) | (k, v) <- sorted_res]

        g_children d (CountLine b _ _) = do
          let Just cs = M.lookup b res
          cs' <- run dbg $ forM (S.toList cs) $ \c -> do
            c' <- GD.dereferenceClosure c
            return $ ListFullClosure $ Closure c c'
          children' <- traverse (traverse (fillListItem d)) $ zipWith (\n c -> (show @Int n, c)) [0..] cs'
          mapM (\(lbl, child) -> FieldLine <$> getClosureDetails d (pack lbl) child) children'
        g_children d (FieldLine c) = map FieldLine <$> getChildren d c

        renderHeaderPane (CountLine k l n) = vBox
          [ labelled "Count     " $ vLimit 1 $ str (show n)
          , labelled "Size      " $ vLimit 1 $ renderBytes l
          , labelled "Total Size" $ vLimit 1 $ renderBytes (n * l)
          , strWrap (take 100 $ show k)
          ]
        renderHeaderPane (FieldLine c) = renderClosureDetails c

        tree = mkIOTree dbg top_closure g_children renderArrWordsLines id
    put (os & resetFooter
            & treeMode .~ Searched renderHeaderPane tree
        )

