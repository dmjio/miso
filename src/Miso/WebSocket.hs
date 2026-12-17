-----------------------------------------------------------------------------
{-# LANGUAGE TypeApplications           #-}
{-# LANGUAGE CPP                        #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  Miso.WebSocket
-- Copyright   :  (C) 2016-2026 David M. Johnson
-- License     :  BSD3-style (see the file LICENSE)
-- Maintainer  :  David M. Johnson <code@dmj.io>
-- Stability   :  experimental
-- Portability :  non-portable
--
-- = Overview
--
-- "Miso.WebSocket" provides a full-duplex
-- <https://developer.mozilla.org/en-US/docs/Web/API/WebSocket WebSocket>
-- client that integrates directly into the MVU loop. Every operation
-- — connecting, sending, and closing — returns an t'Miso.Effect.Effect',
-- making WebSocket communication a first-class citizen of the @update@
-- function.
--
-- = Quick start
--
-- @
-- import "Miso"
-- import "Miso.WebSocket"
--
-- data Action
--   = Connect
--   | Connected  t'WebSocket'
--   | Received   t'Miso.String.MisoString'
--   | Disconnected t'Closed'
--   | WsError    t'Miso.String.MisoString'
--   | Send       t'Miso.String.MisoString'
--   | Disconnect
--
-- -- Hold the socket handle in the model so we can send later
-- data Model = Model { ws :: t'WebSocket' }
--
-- update :: Action -> t'Miso.Effect.Effect' p props Model Action
-- update Connect =
--   'connectText' \"wss:\/\/echo.websocket.org\"
--     Connected Disconnected Received WsError
-- update (Connected sock) =
--   'Miso.State.modify' (\\m -> m { ws = sock })
-- update (Received msg) =
--   'Miso.Effect.io_' (consoleLog msg)
-- update (Send txt) = do
--   sock <- 'Miso.State.gets' ws
--   'sendText' sock txt
-- update Disconnect = do
--   sock <- 'Miso.State.gets' ws
--   'close' sock
-- update _ = pure ()
-- @
--
-- = Connection variants
--
-- Five @connect@ functions cover every wire format. They all share the
-- same callback signature — @onOpen@, @onClosed@, @onMessage@, @onError@
-- — but differ in how the message payload is decoded:
--
-- ['connectText'] t'Miso.String.MisoString' — plain UTF-8 text
-- ['connectJSON'] @json@ (@t'Miso.JSON.FromJSON'@ json) — auto-decoded from JSON
-- ['connectBLOB'] t'Blob' — raw binary Blob
-- ['connectArrayBuffer'] t'ArrayBuffer' — raw binary buffer
-- ['connect'] @'Payload' json@ — mixed; caller pattern-matches the payload ADT
--
-- = Sending messages
--
-- The t'WebSocket' handle delivered to @onOpen@ must be stored in the
-- model and passed to each send call:
--
-- @
-- 'sendText'        :: t'WebSocket' -> t'Miso.String.MisoString' -> t'Miso.Effect.Effect' p props model action
-- 'sendJSON'        :: t'Miso.JSON.ToJSON' json => t'WebSocket' -> json -> t'Miso.Effect.Effect' p props model action
-- 'sendBLOB'        :: t'WebSocket' -> t'Blob' -> t'Miso.Effect.Effect' p props model action
-- 'sendArrayBuffer' :: t'WebSocket' -> t'ArrayBuffer' -> t'Miso.Effect.Effect' p props model action
-- @
--
-- = Lifecycle
--
-- * Always call 'close' when the connection is no longer needed to avoid
--   resource leaks. It is safe to call 'close' multiple times — subsequent
--   calls are no-ops.
-- * A send on a socket that is not open is a no-op. The @onClosed@ callback is how you
--   learn that a connection has gone, so re-send after you reconnect.
-- * 'socketState' lets you query the current 'SocketState'
--   (@CONNECTING@, @OPEN@, @CLOSING@, @CLOSED@) asynchronously.
-- * 'protocol' returns the subprotocol the server selected from the
--   'protocols' requested via the @connect*With@ variants.
-- * 'emptyWebSocket' (@= -1@) is a null sentinel you can store in the
--   model before a connection has been established.
--
-- = Sharing a connection between components
--
-- A t'WebSocket' can be passed to other components, e.g. to a child via
-- @props@. Any component holding it can send on it, query its 'socketState'
-- or 'protocol', and 'close' it. Two things stay with the component that
-- opened the connection:
--
-- * Its callbacks: @onOpen@, @onClosed@, @onMessage@ and @onError@ deliver
--   actions to that component only. Forward received messages yourself (e.g.
--   through @props@ or mail) if other components need them.
-- * Its lifetime: the connection is closed when that component unmounts. To
--   share a connection that outlives a component, open it in a component
--   that stays mounted, such as the root.
--
-- = Types
--
-- * t'WebSocket' — an opaque integer file descriptor returned by @onOpen@.
-- * @URL@ — alias for t'Miso.String.MisoString'.
-- * 'SocketState' — four-state enum mirroring the JS @readyState@ property.
-- * t'Closed' — close event data: 'closedCode', 'wasClean', 'reason'.
-- * 'CloseCode' — typed close codes from
--   <https://developer.mozilla.org/en-US/docs/Web/API/CloseEvent/code RFC 6455>.
-- * 'Payload' — @JSON value | BLOB Blob | TEXT MisoString | BUFFER ArrayBuffer@.
-- * t'Blob' / t'ArrayBuffer' — re-exported from @Miso.FFI.Internal@.
--
-- = See also
--
-- * "Miso.EventSource" — Server-Sent Events (SSE), a unidirectional alternative
-- * "Miso.Fetch" — one-shot HTTP requests
-- * "Miso.Effect" — t'Miso.Effect.Effect', 'Miso.Effect.io_'
----------------------------------------------------------------------------
module Miso.WebSocket
  ( -- *** t'WebSocket'
    connect
  , connectJSON
  , connectText
  , connectBLOB
  , connectArrayBuffer
  , connectWith
  , connectJSONWith
  , connectTextWith
  , connectBLOBWith
  , connectArrayBufferWith
  , sendText
  , sendJSON
  , sendBLOB
  , sendArrayBuffer
  , close
  , socketState
  , protocol
  -- *** Defaults
  , emptyWebSocket
  -- *** Types
  , ConnectOptions (..)
  , defaultConnectOptions
  , WebSocket   (..)
  , URL
  , SocketState (..)
  , CloseCode   (..)
  , Closed      (..)
  , Payload     (..)
  , Blob        (..)
  , ArrayBuffer (..)
  ) where
-----------------------------------------------------------------------------
import           Miso.Effect
import           Miso.JSON
import           Miso.Runtime
import           Miso.String (MisoString)
import           Miso.FFI (Blob(..), ArrayBuffer(..))
-----------------------------------------------------------------------------
-- | <https://developer.mozilla.org/en-US/docs/Web/API/WebSocket>
--
-- Establishes a t'WebSocket' server that receives potentially multiple different t'Payload'.
--
-- It's more common to use 'connectJSON' or 'connectText'. But 'connect' can be used to received multiple
-- different kinds of data from a t'WebSocket' server.
--
connect
  :: FromJSON json
  => URL
  -- ^ URL endpoint for a t'WebSocket' connection
  -> (WebSocket -> action)
  -- ^ @onOpen@ callback w/ t'WebSocket' object for successful connection. t'WebSocket' is used here to send messages.
  -> (Closed -> action)
  -- ^ @onClosed@ method that is called when a t'WebSocket' connection has closed.
  -> (Payload json -> action)
  -- ^ @onMessage@ is a callback invoked when a message has been received from the t'WebSocket' server.
  -> (MisoString -> action)
  -- ^ Error message callback
  -> Effect context props model action
connect = connectWith defaultConnectOptions
-----------------------------------------------------------------------------
-- | <https://developer.mozilla.org/en-US/docs/Web/API/WebSocket>
--
-- Establishes a t'WebSocket' server that assumes a JSON-encoded protocol.
--
connectJSON
  :: FromJSON json
  => URL
  -- ^ URL endpoint for a t'WebSocket' connection
  -> (WebSocket -> action)
  -- ^ @onOpen@ callback w/ t'WebSocket' object for successful connection. t'WebSocket' is used here to send messages.
  -> (Closed -> action)
  -- ^ @onClosed@ method that is called when a t'WebSocket' connection has closed.
  -> (json -> action)
  -- ^ @onMessage@ is a callback invoked when a JSON-encoded message has been received from the t'WebSocket' server.
  -> (MisoString -> action)
  -- ^ Error message callback
  -> Effect context props model action
connectJSON = connectJSONWith defaultConnectOptions
-----------------------------------------------------------------------------
-- | <https://developer.mozilla.org/en-US/docs/Web/API/WebSocket>
--
-- Establishes a t'WebSocket' server that assumes a text-encoded protocol.
--
connectText
  :: URL
  -- ^ URL endpoint for a t'WebSocket' connection
  -> (WebSocket -> action)
  -- ^ @onOpen@ callback w/ t'WebSocket' object for successful connection. t'WebSocket' is used here to send messages.
  -> (Closed -> action)
  -- ^ @onClosed@ method that is called when a t'WebSocket' connection has closed.
  -> (MisoString -> action)
  -- ^ @onMessage@ is a callback invoked when a text-encoded message has been received from the t'WebSocket' server.
  -> (MisoString -> action)
  -- ^ Error message callback
  -> Effect context props model action
connectText = connectTextWith defaultConnectOptions
-----------------------------------------------------------------------------
-- | <https://developer.mozilla.org/en-US/docs/Web/API/WebSocket>
--
-- Establishes a t'WebSocket' server that assumes a binary-encoded protocol.
--
connectBLOB
  :: URL
  -- ^ URL endpoint for a t'WebSocket' connection
  -> (WebSocket -> action)
  -- ^ @onOpen@ callback w/ t'WebSocket' object for successful connection. t'WebSocket' is used here to send messages.
  -> (Closed -> action)
  -- ^ @onClosed@ method that is called when a t'WebSocket' connection has closed.
  -> (Blob -> action)
  -- ^ @onMessage@ is a callback invoked when a binary-encoded message has been received from the t'WebSocket' server.
  -> (MisoString -> action)
  -- ^ @onError@ callback
  -> Effect context props model action
connectBLOB = connectBLOBWith defaultConnectOptions
-----------------------------------------------------------------------------
-- | <https://developer.mozilla.org/en-US/docs/Web/API/WebSocket>
--
-- Establishes a t'WebSocket' server that assumes an t'ArrayBuffer' protocol.
--
connectArrayBuffer
  :: URL
  -- ^ URL endpoint for a t'WebSocket' connection
  -> (WebSocket -> action)
  -- ^ @onOpen@ callback w/ t'WebSocket' object for successful connection. t'WebSocket' is used here to send messages.
  -> (Closed -> action)
  -- ^ @onClosed@ method that is called when a t'WebSocket' connection has closed.
  -> (ArrayBuffer -> action)
  -- ^ @onMessage@ is a callback invoked when an t'ArrayBuffer' message has been received from the t'WebSocket' server.
  -> (MisoString -> action)
  -- ^ @onError@ callback
  -> Effect context props model action
connectArrayBuffer = connectArrayBufferWith defaultConnectOptions
-----------------------------------------------------------------------------
-- | 'connect' with t'ConnectOptions', e.g. to request subprotocols.
--
-- @
-- connectWith defaultConnectOptions { protocols = ["graphql-transport-ws"] } url ...
-- @
--
-- @since 1.16.0.0
connectWith
  :: FromJSON json
  => ConnectOptions
  -> URL
  -> (WebSocket -> action)
  -> (Closed -> action)
  -> (Payload json -> action)
  -> (MisoString -> action)
  -> Effect context props model action
connectWith = websocketConnect
-----------------------------------------------------------------------------
-- | 'connectJSON' with t'ConnectOptions'.
--
-- @since 1.16.0.0
connectJSONWith
  :: FromJSON json
  => ConnectOptions
  -> URL
  -> (WebSocket -> action)
  -> (Closed -> action)
  -> (json -> action)
  -> (MisoString -> action)
  -> Effect context props model action
connectJSONWith = websocketConnectJSON
-----------------------------------------------------------------------------
-- | 'connectText' with t'ConnectOptions'.
--
-- @since 1.16.0.0
connectTextWith
  :: ConnectOptions
  -> URL
  -> (WebSocket -> action)
  -> (Closed -> action)
  -> (MisoString -> action)
  -> (MisoString -> action)
  -> Effect context props model action
connectTextWith = websocketConnectText
-----------------------------------------------------------------------------
-- | 'connectBLOB' with t'ConnectOptions'.
--
-- @since 1.16.0.0
connectBLOBWith
  :: ConnectOptions
  -> URL
  -> (WebSocket -> action)
  -> (Closed -> action)
  -> (Blob -> action)
  -> (MisoString -> action)
  -> Effect context props model action
connectBLOBWith = websocketConnectBLOB
-----------------------------------------------------------------------------
-- | 'connectArrayBuffer' with t'ConnectOptions'.
--
-- @since 1.16.0.0
connectArrayBufferWith
  :: ConnectOptions
  -> URL
  -> (WebSocket -> action)
  -> (Closed -> action)
  -> (ArrayBuffer -> action)
  -> (MisoString -> action)
  -> Effect context props model action
connectArrayBufferWith = websocketConnectArrayBuffer
-----------------------------------------------------------------------------
-- | <https://developer.mozilla.org/en-US/docs/Web/API/WebSocket/protocol>
--
-- The subprotocol the server selected from 'protocols', or 'Nothing'.
-- Query it after @onOpen@.
--
-- @since 1.16.0.0
protocol
  :: WebSocket
  -> (Maybe MisoString -> action)
  -> Effect context props model action
protocol = websocketProtocol
-----------------------------------------------------------------------------
-- | <https://developer.mozilla.org/en-US/docs/Web/API/WebSocket/send>
--
-- @
--
-- data Person = Person { name :: MisoString, age :: Int }
--   deriving (Show, Eq)
--
-- instance ToJSON Person where
--   toJSON (Person name age) = object [ "name" .= name, "age" .= age ]
--
-- test :: WebSocket -> Effect context props model action
-- test connection = do
--   sendJSON (connection :: WebSocket) (Person "alice" 42)
--   sendJSON (connection :: WebSocket) (Person "bob" 42)
--
-- @
--
sendJSON
  :: ToJSON json
  => WebSocket
  -- ^ t'WebSocket' descriptor required to send a message to the server.
  -> json
  -- ^ A JSON-encoded message
  -> Effect context props model action
sendJSON socket x = websocketSend socket (JSON x)
-----------------------------------------------------------------------------
-- | <https://developer.mozilla.org/en-US/docs/Web/API/WebSocket/send>
sendBLOB
  :: WebSocket
  -- ^ t'WebSocket' descriptor required to send a message to the server.
  -> Blob
  -- ^ An t'Blob' payload to send to the t'WebSocket' server
  -> Effect context props model action
sendBLOB socket x = websocketSend @() socket (blob x)
-----------------------------------------------------------------------------
-- | <https://developer.mozilla.org/en-US/docs/Web/API/WebSocket/send>
sendArrayBuffer
  :: WebSocket
  -- ^ t'WebSocket' descriptor required to send a message to the server.
  -> ArrayBuffer
  -- ^ An t'ArrayBuffer' payload to send to the t'WebSocket' server
  -> Effect context props model action
sendArrayBuffer socket x = websocketSend @() socket (arrayBuffer x)
-----------------------------------------------------------------------------
-- | <https://developer.mozilla.org/en-US/docs/Web/API/WebSocket/send>
sendText
  :: WebSocket
  -- ^ t'WebSocket' descriptor required to send a message to the server.
  -> MisoString
  -- ^ A text payload to send to t'WebSocket' server
  -> Effect context props model action
sendText socket x = websocketSend @() socket (TEXT x)
-----------------------------------------------------------------------------
-- | <https://developer.mozilla.org/en-US/docs/Web/API/WebSocket/close>
--
-- It is very important to close the t'WebSocket', otherwise leaks can occur.
--
-- 'close' is a no-op if invoked multiple times.
--
close
  :: WebSocket
  -- ^ t'WebSocket' descriptor required to close the socket on the server.
  -> Effect context props model action
close = websocketClose
-----------------------------------------------------------------------------
