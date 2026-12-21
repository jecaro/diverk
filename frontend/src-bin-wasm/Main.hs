{-# LANGUAGE ForeignFunctionInterface #-}

module WasmMain (main) where

import qualified Frontend
import qualified Language.Javascript.JSaddle.Wasm as JSaddle
import Reflex.Dom.Core
import qualified Route

foreign export javascript "hs_start" main :: IO ()

main :: IO ()
main =
  JSaddle.run $
    mainWidgetWithHead Frontend.head $
      Route.run Frontend.body
