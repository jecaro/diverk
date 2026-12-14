module Main (main) where

import qualified Data.ByteString.Char8 as BC
import qualified Data.Text as Text
import qualified Frontend
import qualified Language.Javascript.JSaddle.WebSockets as JSaddle
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.TLS as HTTP
import qualified Network.Wai as Wai
import qualified Network.Wai.Application.Static as Wai
import qualified Network.Wai.Handler.Warp as Warp
import qualified Network.WebSockets as WebSocket
import Reflex.Dom.Core
import qualified Route

githubProxy :: HTTP.Manager -> Wai.Middleware
githubProxy mgr app request respond = case Wai.pathInfo request of
  ("api" : "github" : pathSegments) -> proxy pathSegments
  _ -> app request respond
  where
    proxy pathSegments = do
      let path = Text.intercalate "/" pathSegments
          queryString = BC.unpack $ Wai.rawQueryString request
          url = "https://api.github.com/" <> Text.unpack path <> queryString
          headers =
            filter
              ((`elem` allowedHeaders) . fst)
              (Wai.requestHeaders request)
      initRequest <- HTTP.parseRequest url
      let githubRequest =
            initRequest
              { HTTP.requestHeaders = headers,
                HTTP.decompress = const False
              }
      response <- HTTP.httpLbs githubRequest mgr
      respond $
        Wai.responseLBS
          (HTTP.responseStatus response)
          (HTTP.responseHeaders response)
          (HTTP.responseBody response)
    allowedHeaders = ["Authorization", "Accept", "Content-Type", "User-Agent"]

main :: IO ()
main = do
  manager <- HTTP.newTlsManager
  app <-
    JSaddle.jsaddleOr
      WebSocket.defaultConnectionOptions
      (mainWidgetWithHead Frontend.head $ Route.run Frontend.body)
      fallback
  putStrLn "serving app on http://localhost:3000"
  -- Outside jsaddleOr, which turns 404 responses into its index page
  Warp.run 3000 $ githubProxy manager app
  where
    static :: Wai.Application
    static = Wai.staticApp $ Wai.defaultFileServerSettings "static/out"

    fallback :: Wai.Application
    fallback request respond = case Wai.pathInfo request of
      ("css" : _) -> static request respond
      ("fontawesome" : _) -> static request respond
      _ -> JSaddle.jsaddleApp request respond
