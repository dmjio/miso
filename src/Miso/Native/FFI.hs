-----------------------------------------------------------------------------
{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  Miso.Native.FFI
-- Copyright   :  (C) 2016-2026 David M. Johnson
-- License     :  BSD3-style (see the file LICENSE)
-- Maintainer  :  David M. Johnson <code@dmj.io>
-- Stability   :  experimental
-- Portability :  non-portable
--
-- @since 1.13.0.0
----------------------------------------------------------------------------
module Miso.Native.FFI
  ( -- *** Lynx specific FFI
    setInterval
  , clearInterval
  , invokeExec
  , enableDebugging
  ) where
----------------------------------------------------------------------------
#ifdef __MHS__
import Prelude hiding (mapM, mapM_, sequence, sequence_)
import Control.Monad hiding (forM, forM_, mapM, mapM_, sequence, sequence_)
import Data.Foldable (forM_, mapM_, sequence_)
import Data.Traversable (forM, mapM, sequence)
#else
import Control.Monad
#endif
-----------------------------------------------------------------------------
import Miso
-----------------------------------------------------------------------------
-- | Make 'Miso.FFI.consoleError' messages show up in the device log.
--
-- On a device, console output is normally visible only with a debugger
-- attached. After this call, every 'Miso.FFI.consoleError' message (and some
-- of miso's own startup errors) also appears in the system log, prefixed
-- @[miso]@: grep for it in @idevicesyslog@ (iOS) or @adb logcat@ (Android).
-- Other @console.error@ calls from JavaScript are not included.
--
-- Applies from the moment it is called; call it at the top of @main@ to
-- capture the whole session.
enableDebugging :: IO ()
enableDebugging = set "debug" True . Object =<< jsg "globalThis"
-----------------------------------------------------------------------------
-- | <https://lynxjs.org/api/lynx-api/global/set-interval.html>
--
setInterval :: Double -> IO () -> IO Double
setInterval delay f = do
  cb <- toJSVal =<< asyncCallback f
  v <- toJSVal delay
  result <- jsg "lynx" # "setInterval" $ ([cb, v] :: [JSVal])
  fromJSValUnchecked result
-----------------------------------------------------------------------------
-- | <https://lynxjs.org/api/lynx-api/global/clear-interval.html>
--
clearInterval :: Double -> IO Double
clearInterval intervalId = do
  result <- jsg "lynx" # "clearInterval" $ [intervalId]
  fromJSValUnchecked result
-----------------------------------------------------------------------------
-- | <https://lynxjs.org/api/lynx-api/nodes-ref/nodes-ref-invoke.html>
--
-- Used to call methods on elements in @view_@, @image_@, etc.
-- We use this internally to implement the various @Method@ sections
-- per the lynx docs.
--
-- > invokeExec "gifs" "startAnimate" :: IO ()
--
-- @ 
-- lynx.createSelectorQuery()
--   .select('#gifs')
--   .invoke({
--    method: @startAnimate@，
--  }).exec();
-- @
--
--
-- > invoke
--
invokeExec
  :: (ToJSVal params, FromJSVal argument)
  => MisoString
  -- ^ method
  -> MisoString
  -- ^ selector
  -> params
  -- ^ params
  -> (argument -> action)
  -- ^ successful
  -> (MisoString -> action)
  -- ^ errorful
  -> Effect context props model action
invokeExec method selector params successful errorful = do
  withSink $ \sink -> do
    selector_ <- toJSVal selector
    successful_ <- toJSVal =<< do
      asyncCallback1 $ \arg -> do
        result <- fromJSValUnchecked arg
        sink (successful result)
    errorful_ <- toJSVal =<< do
      asyncCallback1 $ \arg -> do
        rect <- fromJSValUnchecked arg
        sink (errorful rect)
    params_ <- toJSVal params
    method__ <- toJSVal method
    void $ do
      jsg "globalThis" # "invokeExec" $
        [ selector_
        , method__
        , params_
        , successful_
        , errorful_
        ]
-----------------------------------------------------------------------------
