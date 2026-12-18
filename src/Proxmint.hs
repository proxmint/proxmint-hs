{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Proxmint
-- Description : Client for the Proxmint free proxy list and price list
-- License     : MIT
--
-- A client for two public Proxmint API endpoints that need no key
-- (<https://proxmint.com/docs/api>):
--
-- * the free proxy list: HTTP, HTTPS, SOCKS4 and SOCKS5 proxies, each checked with
--   a real request through it within the last 30 minutes, and
-- * the price list of the paid proxy pools.
--
-- > import qualified Proxmint as P
-- >
-- > main :: IO ()
-- > main = do
-- >   urls <- P.freeProxyUrls P.defaultFilters { P.byProtocol = Just P.Socks5, P.byCountry = Just "de", P.limit = 50 }
-- >   mapM_ putStrLn urls
--
-- Calls block and share http-client-tls's global connection manager. A failed
-- request throws http-client's @HttpException@; HTTP 429 means the free list's limit
-- of 60 requests a minute per IP was hit. An answer that is not the expected JSON
-- throws 'ProxmintError'.
module Proxmint
  ( -- * Free proxy list
    freeProxies
  , freeProxyUrls
  , Filters (..)
  , defaultFilters
  , Protocol (..)
  , Anonymity (..)
  , Order (..)
  , FreeProxy (..)
  , proxyUrl
    -- * Prices
  , pricing
  , Pool (..)
  , Pricing (..)
  , Product (..)
  , Pack (..)
    -- * Errors
  , ProxmintError (..)
  ) where

import Control.Exception (Exception, throwIO)
import Control.Monad (when)
import Data.Aeson (FromJSON (..), eitherDecode, withObject, (.!=), (.:), (.:?))
import Data.Char (isAscii, isLetter, toLower)
import Data.List (intercalate)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Network.HTTP.Client (httpLbs, parseRequest, requestHeaders, responseBody, setRequestCheckStatus)
import Network.HTTP.Client.TLS (getGlobalManager)

-- | Proxy protocol.
data Protocol = Http | Https | Socks4 | Socks5
  deriving (Eq, Show, Read, Enum, Bounded)

-- | How much a proxy reveals about the client behind it.
data Anonymity = Elite | Anonymous | Transparent
  deriving (Eq, Show, Read, Enum, Bounded)

-- | Sort order of the list.
data Order
  = ByScore    -- ^ Best first: uptime, latency and recency together.
  | ByLatency  -- ^ Fastest first.
  | ByUptime   -- ^ Most reliable first.
  | ByChecked  -- ^ Most recently checked first.
  deriving (Eq, Show, Read, Enum, Bounded)

-- | What to ask the free proxy list for.
data Filters = Filters
  { byProtocol  :: Maybe Protocol
  , byCountry   :: Maybe Text   -- ^ ISO 3166-1 alpha-2 code, such as @"de"@.
  , byAnonymity :: Maybe Anonymity
  , orderBy     :: Order
  , limit       :: Int          -- ^ Rows wanted. Paged past the API's 200-row cap.
  } deriving (Eq, Show)

-- | The 20 best proxies of any kind.
defaultFilters :: Filters
defaultFilters = Filters Nothing Nothing Nothing ByScore 20

-- | One live proxy, as the API returns it.
data FreeProxy = FreeProxy
  { ip            :: Text
  , port          :: Int
  , protocol      :: Text           -- ^ @http@, @https@, @socks4@ or @socks5@.
  , countryCode   :: Maybe Text     -- ^ Lowercase ISO 3166-1 alpha-2, such as @de@.
  , countryName   :: Maybe Text
  , anonymity     :: Maybe Text     -- ^ @elite@, @anonymous@ or @transparent@; 'Nothing' while unmeasured.
  , latencyMs     :: Maybe Int      -- ^ Round trip of the last successful check.
  , uptimePct     :: Double         -- ^ Share of recent checks that passed, 0 to 100.
  , score         :: Double         -- ^ Rank from uptime, latency and recency.
  , lastCheckedAt :: Maybe UTCTime  -- ^ When it last passed a check.
  } deriving (Eq, Show)

instance FromJSON FreeProxy where
  parseJSON = withObject "FreeProxy" $ \o ->
    FreeProxy
      <$> o .: "ip"
      <*> o .: "port"
      <*> o .: "protocol"
      <*> o .:? "countryCode"
      <*> o .:? "countryName"
      <*> o .:? "anonymity"
      <*> o .:? "latencyMs"
      <*> o .: "uptimePct"
      <*> o .: "score"
      <*> o .:? "lastCheckedAt"

-- | The URL to hand an HTTP client, such as @socks5://203.0.113.7:1080@. An @https@
-- proxy is an HTTP proxy that can tunnel TLS with CONNECT, so it gets @http://@: an
-- @https://@ URL would make the client attempt TLS to the proxy itself.
proxyUrl :: FreeProxy -> String
proxyUrl p = scheme ++ "://" ++ T.unpack (ip p) ++ ":" ++ show (port p)
  where scheme = if protocol p == "https" then "http" else T.unpack (protocol p)

-- | One page of the free proxy list.
data Page = Page [FreeProxy] Int

instance FromJSON Page where
  parseJSON = withObject "Page" $ \o -> Page <$> o .: "rows" <*> o .: "total"

-- | Live proxies matching the filters, in the asked order.
freeProxies :: Filters -> IO [FreeProxy]
freeProxies f = do
  when (limit f < 1) $ throwIO (InvalidArgument "limit must be at least 1")
  country <- traverse checkCountry (byCountry f)
  let size = min (limit f) 200 -- the server's cap; fixed, since it skips (page - 1) * pageSize rows
      filters =
        [ (k, v)
        | (k, Just v) <-
            [ ("protocol", lower . show <$> byProtocol f)
            , ("country", country)
            , ("anonymity", lower . show <$> byAnonymity f)
            ]
        ]
      query :: Int -> String
      query page =
        intercalate "&" [k ++ "=" ++ v | (k, v) <- filters ++ [("sort", lower (drop 2 (show (orderBy f)))), ("page", show page), ("pageSize", show size)]]
      go :: Int -> Int -> IO [FreeProxy]
      go page got = do
        Page rows total <- getJson ("https://proxmint.com/api/free-proxies?" ++ query page)
        let got' = got + length rows
        -- The pool can run out before the limit is reached.
        rest <- if null rows || got' >= limit f || got' >= total then pure [] else go (page + 1) got'
        pure (rows ++ rest)
  take (limit f) <$> go 1 0
  where
    checkCountry c
      | T.length c == 2 && T.all (\x -> isAscii x && isLetter x) c = pure (lower (T.unpack c))
      | otherwise = throwIO (InvalidArgument "country must be a two-letter ISO 3166-1 code such as \"de\"")

-- | 'freeProxies' as URLs; see 'proxyUrl'.
freeProxyUrls :: Filters -> IO [String]
freeProxyUrls = fmap (map proxyUrl) . freeProxies

-- | A paid proxy pool.
data Pool = Datacenter | Residential | PremiumResidential | Mobile
  deriving (Eq, Show, Read, Enum, Bounded)

-- | List prices of the paid pools.
data Pricing = Pricing
  { currency :: Text     -- ^ @USD@.
  , products :: [Product]
  , notes    :: [Text]   -- ^ Targeting surcharges and other terms.
  } deriving (Eq, Show)

-- | Prices of one pool.
data Product = Product
  { productId   :: Text    -- ^ Such as @residential@ or @premium-residential@.
  , productName :: Text    -- ^ Such as @Premium Residential@.
  , packs       :: [Pack]
  } deriving (Eq, Show)

-- | A prepaid bandwidth pack.
data Pack = Pack
  { gb       :: Int
  , priceUsd :: Double
  , perGbUsd :: Double
  } deriving (Eq, Show)

instance FromJSON Pricing where
  parseJSON = withObject "Pricing" $ \o ->
    Pricing <$> o .: "currency" <*> o .: "products" <*> o .:? "notes" .!= []

instance FromJSON Product where
  parseJSON = withObject "Product" $ \o ->
    Product <$> o .: "product" <*> o .: "name" <*> o .: "packs"

instance FromJSON Pack where
  parseJSON = withObject "Pack" $ \o ->
    Pack <$> o .: "gb" <*> o .: "priceUsd" <*> o .: "perGbUsd"

-- | Pack sizes, prices and price per GB, for one pool or all of them.
pricing :: Maybe Pool -> IO Pricing
pricing pool = getJson ("https://proxmint.com/api/v1/pricing" ++ maybe "" (("?product=" ++) . poolId) pool)
  where
    poolId Datacenter = "datacenter"
    poolId Residential = "residential"
    poolId PremiumResidential = "premium-residential"
    poolId Mobile = "mobile"

-- | Why a call could not be made, or its answer not read.
data ProxmintError
  = InvalidArgument String  -- ^ A filter value the API would not accept.
  | BadResponse String      -- ^ The answer was not the expected JSON.
  deriving (Eq, Show)

instance Exception ProxmintError

getJson :: FromJSON a => String -> IO a
getJson url = do
  manager <- getGlobalManager
  req <- parseRequest url
  let headers = [("Accept", "application/json"), ("User-Agent", "proxmint-haskell/0.1.0.0 (+https://proxmint.com/docs/api)")]
  res <- httpLbs (setRequestCheckStatus req {requestHeaders = headers}) manager
  either (throwIO . BadResponse) pure (eitherDecode (responseBody res))

lower :: String -> String
lower = map toLower
