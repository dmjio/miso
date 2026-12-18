-----------------------------------------------------------------------------
-- |
-- Module      :  GHC.StaticPtr
-- Copyright   :  (C) 2016-2026 David M. Johnson
-- License     :  BSD3-style (see the file LICENSE)
-- Maintainer  :  David M. Johnson <code@dmj.io>
-- Stability   :  experimental
-- Portability :  non-portable
--
-- GHC's "GHC.StaticPtr" for MicroHs, on top of MicroHs's "Mhs.StaticPtr".
-- A static pointer is identified there by the name of the definition that the
-- compiler makes for the @static@ form; the 'StaticKey' is the MD5 of that name.
-----------------------------------------------------------------------------
module GHC.StaticPtr
  ( StaticPtr
  , StaticKey
  , staticKey
  , deRefStaticPtr
  , unsafeLookupStaticPtr
  , staticPtrKeys
  ) where
-----------------------------------------------------------------------------
import qualified Data.Map.Strict as M
import           GHC.Fingerprint (Fingerprint (..))
import           Mhs.StaticPtr (StaticPtr, deRefStaticPtr, staticPtrName, staticPtrNames)
import qualified Mhs.StaticPtr as S
import           Numeric (readHex)
import           System.IO.MD5 (md5String)
-----------------------------------------------------------------------------
type StaticKey = Fingerprint
-----------------------------------------------------------------------------
staticKey :: StaticPtr a -> StaticKey
staticKey p = M.findWithDefault (nameKey n) n keys
  where n = staticPtrName p
-----------------------------------------------------------------------------
unsafeLookupStaticPtr :: StaticKey -> IO (Maybe (StaticPtr a))
unsafeLookupStaticPtr k = pure (M.lookup k names >>= S.unsafeLookupStaticPtr)
-----------------------------------------------------------------------------
staticPtrKeys :: IO [StaticKey]
staticPtrKeys = pure (M.keys names)
-----------------------------------------------------------------------------
-- | The key of every static pointer in the program, by name.
keys :: M.Map String StaticKey
keys = M.fromList [ (n, nameKey n) | n <- staticPtrNames ]
-----------------------------------------------------------------------------
names :: M.Map StaticKey String
names = M.fromList [ (k, n) | (n, k) <- M.toList keys ]
-----------------------------------------------------------------------------
nameKey :: String -> StaticKey
nameKey n = Fingerprint (hex a) (hex b)
  where
    -- show gives "MD5 " and 32 hex digits
    (a, b) = splitAt 16 (drop 4 (show (md5String n)))
    hex s = case readHex s of
      [(w, "")] -> w
      _         -> error ("GHC.StaticPtr: bad MD5 " ++ s)
-----------------------------------------------------------------------------
