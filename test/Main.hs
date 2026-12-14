{-# LANGUAGE CPP #-}
module Main (main) where

import ClientSpec qualified
#ifdef TLS
import ManagerSpec qualified
#endif
import ResetSpec qualified
import RetrySpec qualified
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  ClientSpec.spec
  RetrySpec.spec
  ResetSpec.spec
#ifdef TLS
  ManagerSpec.spec
#endif
