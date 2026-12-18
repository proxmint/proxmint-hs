{-# LANGUAGE OverloadedStrings #-}

-- | Offline: decodes JSON in the shape the live API returns. No network.
module Main (main) where

import Control.Monad (unless)
import Data.Aeson (eitherDecode)
import qualified Data.ByteString.Lazy.Char8 as L
import Proxmint
import System.Exit (exitFailure)

main :: IO ()
main = do
  ps <- either fail pure (eitherDecode rowsJson) :: IO [FreeProxy]
  pr <- either fail pure (eitherDecode pricingJson) :: IO Pricing
  let firstPacks = concatMap packs (take 1 (products pr))
      checks =
        [ ("ports", map port ps == [1080, 3128, 8080])
        , ("anonymity", map anonymity ps == [Nothing, Just "elite", Nothing])
        , ("latency", map latencyMs ps == [Just 120, Just 250, Nothing])
        , ("timestamp", map (fmap show . lastCheckedAt) ps == [Just "2026-12-18 21:56:09.592 UTC", Just "2026-12-18 21:50:00 UTC", Nothing])
        , ("urls", map proxyUrl ps == ["socks5://1.2.3.4:1080", "http://5.6.7.8:3128", "http://9.9.9.9:8080"])
        , ("currency", currency pr == "USD")
        , ("products", map productId (products pr) == ["datacenter", "premium-residential"])
        , ("packs", map gb firstPacks == [5, 10])
        , ("prices", map perGbUsd firstPacks == [0.97, 0.94])
        , ("notes", length (notes pr) == 1)
        ]
      failed = [name | (name, ok) <- checks, not ok]
  unless (null failed) $ do
    putStrLn ("failed: " ++ unwords failed)
    exitFailure
  putStrLn ("all " ++ show (length checks) ++ " checks passed")

-- The "rows" of GET /api/free-proxies.
rowsJson :: L.ByteString
rowsJson =
  L.pack $
    unlines
      [ "[{\"ip\":\"1.2.3.4\",\"port\":1080,\"protocol\":\"socks5\",\"countryCode\":\"de\",\"countryName\":\"Germany\","
      , "  \"anonymity\":null,\"latencyMs\":120,\"uptimePct\":99,\"score\":95,\"lastCheckedAt\":\"2026-12-18T21:56:09.592Z\"},"
      , " {\"ip\":\"5.6.7.8\",\"port\":3128,\"protocol\":\"http\",\"countryCode\":\"us\",\"countryName\":\"United States\","
      , "  \"anonymity\":\"elite\",\"latencyMs\":250,\"uptimePct\":80.5,\"score\":70,\"lastCheckedAt\":\"2026-12-18T21:50:00.000Z\"},"
      , " {\"ip\":\"9.9.9.9\",\"port\":8080,\"protocol\":\"https\",\"countryCode\":null,\"countryName\":null,"
      , "  \"anonymity\":null,\"latencyMs\":null,\"uptimePct\":50,\"score\":40,\"lastCheckedAt\":null}]"
      ]

-- GET /api/v1/pricing, trimmed.
pricingJson :: L.ByteString
pricingJson =
  L.pack $
    unlines
      [ "{\"currency\":\"USD\",\"products\":["
      , "  {\"product\":\"datacenter\",\"name\":\"Datacenter\",\"packs\":["
      , "    {\"gb\":5,\"priceUsd\":4.85,\"perGbUsd\":0.97},{\"gb\":10,\"priceUsd\":9.4,\"perGbUsd\":0.94}]},"
      , "  {\"product\":\"premium-residential\",\"name\":\"Premium Residential\",\"packs\":["
      , "    {\"gb\":1,\"priceUsd\":8.82,\"perGbUsd\":8.82}]}],"
      , " \"notes\":[\"Pricing page: https://proxmint.com/pricing\"]}"
      ]
