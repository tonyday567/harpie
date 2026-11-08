{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import Harpie.Fixed qualified as F
import Harpie.Shape qualified as S

main :: IO ()
main = print $ F.indexes (S.SNats @'[1]) (S.fins @'[3] [1]) (F.range @[2, 3])
