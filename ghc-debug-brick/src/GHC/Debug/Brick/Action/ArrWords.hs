{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE OverloadedStrings #-}
module GHC.Debug.Brick.Action.ArrWords where

import Brick
import Brick.Widgets.Border
import Control.Monad (forM)
import qualified Data.List as List
import Data.Ord (comparing)
import Lens.Micro.Platform
import Data.Text (pack)
import qualified Data.Map as M
import qualified Data.ByteString.Lazy as BS
import qualified Data.Set as S

import GHC.Debug.Brick.Lib as GD
import GHC.Debug.Brick.Model
import GHC.Debug.Brick.Render.Utils
import GHC.Debug.Brick.Render.Closure
import GHC.Debug.Brick.UI.Async
import GHC.Debug.Brick.Render.Histogram
import GHC.Debug.Brick.IOTree
import GHC.Debug.Brick.ClosureDetails

data ArrWordsLine k = CountLine k Int Int | FieldLine ClosureDetails

arrWordsAction :: Debuggee -> EventM n OperationalState ()
arrWordsAction dbg = do
  asyncAction "Counting ARR_WORDS" (arrWordsAnalysis Nothing dbg) $ \res -> do
    os <- get
    let all_res = Prelude.reverse [(k, S.toList v ) | (k, v) <- (List.sortBy (comparing (\(k, v) -> fromIntegral (BS.length k) * S.size v)) (M.toList res))]

        display_res = maybe id take (_resultSize os) all_res

        top_closure = [CountLine k (fromIntegral (BS.length k)) (length v) | (k, v) <- display_res]

        !words_histogram = histogram 8 (concatMap (\(k, bs) -> let sz = BS.length k in replicate (length bs) (Size (fromIntegral sz))) all_res)

        g_children d (CountLine b _ _) = do
          let Just cs = M.lookup b res
          cs' <- run dbg $ forM (S.toList cs) $ \c -> do
            c' <- GD.dereferenceClosure c
            return $ ListFullClosure $ Closure c c'
          children' <- traverse (traverse (fillListItem d)) $ zipWith (\n c -> (show @Int n, c)) [0..] cs'
          mapM (\(lbl, child) -> FieldLine <$> getClosureDetails d (pack lbl) child) children'
        g_children d (FieldLine c) = map FieldLine <$> getChildren d c

        renderHeaderPane (CountLine b l n) = vBox
          [ labelled "Count"      $ vLimit 1 $ str (show n)
          , labelled "Size"       $ vLimit 1 $ renderBytes l
          , labelled "Total Size" $ vLimit 1 $ renderBytes (n * l)
          , strWrap (take 100 $ show b)
          ]
        renderHeaderPane (FieldLine c) = renderClosureDetails c

        renderWithHistogram c = joinBorders (renderHeaderPane c <+>
          (padRight (Pad 1) $ (padLeft Brick.Max $ borderWithLabel (txt "Histogram") $ hLimit 100 $ words_histogram)))

        tree = mkIOTree dbg top_closure g_children renderArrWordsLines id
    put (os & resetFooter
            & treeMode .~ Searched renderWithHistogram tree
        )


renderArrWordsLines :: Show a => ArrWordsLine a -> [Widget n]
renderArrWordsLines (CountLine k l n) = [strLabel (show n), vSpace, renderBytes l, vSpace, strWrap (take 100 $ show k)]
renderArrWordsLines (FieldLine cd) = renderInlineClosureDesc cd

