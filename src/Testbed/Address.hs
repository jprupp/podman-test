-- |
-- Module      : Testbed.Address
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : Linux
--
-- Where a test reaches a service: a Unix socket or a port of the loopback
-- interface. Both runners of the library give their services this one
-- type, so that a test that only needs to connect does not know, or care,
-- whether a container or a plain process stands behind the address
-- ("Testbed.Container", "Testbed.Process", "Testbed").
--
-- It is a module of its own, with nothing about containers in it, so that
-- the plain-process runner can use it without depending on them.
module Testbed.Address
  ( Address (..),
    sockAddr,
    connectTo,
  )
where

import Control.Exception (bracketOnError)
import Network.Socket
  ( Family (..),
    SockAddr (..),
    Socket,
    SocketType (..),
    close,
    connect,
    defaultProtocol,
    socket,
    tupleToHostAddress,
  )

-- | Where the tests reach an endpoint.
data Address
  = -- | a Unix socket at this path on the host
    UnixSocket !FilePath
  | -- | a TCP port of this host, which is always @127.0.0.1@
    TcpPort !String !Int
  deriving (Eq, Ord, Show)

-- | The address as the @network@ package takes it.
sockAddr :: Address -> SockAddr
sockAddr (UnixSocket path) = SockAddrUnix path
sockAddr (TcpPort _ port) = SockAddrInet (fromIntegral port) (tupleToHostAddress (127, 0, 0, 1))

-- | A socket connected to an address. The caller closes it.
connectTo :: Address -> IO Socket
connectTo a = bracketOnError (socket family Stream defaultProtocol) close $ \s -> s <$ connect s (sockAddr a)
  where
    family = case a of
      UnixSocket _ -> AF_UNIX
      TcpPort _ _ -> AF_INET
