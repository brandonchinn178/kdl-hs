module KDL.Decoder.MonadSpec (spec) where

import Skeletest

import KDL.Decoder.SharedSpec.Monad

spec :: Spec
spec = do
  apiSpec
  decodeNodeSpec
  decodeValueSpec
