# proxmint

Haskell client for two public [Proxmint API](https://proxmint.com/docs/api) endpoints that need
no key and no account:

- the [free proxy list](https://proxmint.com/free-proxies): HTTP, HTTPS, SOCKS4 and SOCKS5
  proxies, each proven alive by a real request made through it in the last 30 minutes;
- the list prices of the paid datacenter, residential, premium residential and mobile proxy
  pools.

```cabal
build-depends: proxmint ^>=0.1
```

```haskell
{-# LANGUAGE OverloadedStrings #-}
import qualified Proxmint as P

main :: IO ()
main = do
  proxies <- P.freeProxies P.defaultFilters
    { P.byProtocol = Just P.Socks5, P.byCountry = Just "de", P.limit = 50 }
  mapM_ (\p -> putStrLn (P.proxyUrl p ++ " " ++ show (P.latencyMs p))) proxies

  prices <- P.pricing (Just P.Residential)
  mapM_ (\pk -> print (P.gb pk, P.priceUsd pk)) (concatMap P.packs (P.products prices))
```

| Filter | Values |
|---|---|
| `byProtocol` | `Http`, `Https`, `Socks4` or `Socks5` |
| `byCountry` | a two-letter code such as `"de"` |
| `byAnonymity` | `Elite`, `Anonymous` or `Transparent` |
| `orderBy` | `ByScore` (the default), `ByLatency`, `ByUptime` or `ByChecked` |
| `limit` | rows wanted, 20 by default; paged past the API's 200-row cap |

Each `FreeProxy` has `ip`, `port`, `protocol`, `countryCode`, `countryName`, `anonymity`,
`latencyMs`, `uptimePct`, `score` and `lastCheckedAt`. `proxyUrl` gives the URL an HTTP client
wants. An `https` proxy is an HTTP proxy that can tunnel TLS with CONNECT, so its URL starts
with `http://`.

`pricing Nothing` returns every pool; `pricing (Just pool)` returns one. Each `Product` lists its
`Pack`s with `gb`, `priceUsd` and `perGbUsd`; `notes` carries the targeting surcharge terms.

Calls block. A failed request throws http-client's `HttpException`. The free list allows 60
requests a minute per IP; over that, the call fails with HTTP 429.

## Good to know

Free proxies are run by strangers. They are slow and short-lived, and some log or tamper with
traffic. Use them for testing and research, and never send logged-in or sensitive traffic
through one.

The same list is on the command line as `npx proxmint`, in Python as `pip install proxmint`, and
as plain text and JSON files on [GitHub](https://github.com/proxmint/free-proxy-list).

## Licence

MIT. The list itself is published under CC BY 4.0.
