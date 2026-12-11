{-# LANGUAGE LambdaCase #-}

module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (replicateM, replicateM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Conduit (runConduit, (.|))
import Data.Conduit.List qualified as CL
import Data.IORef
import Lynceus
import Network.HTTP.Client qualified as L
import Network.HTTP.Client.Internal qualified as LI
import Network.HTTP.Req (HttpBody (..))
import Network.HTTP.Types qualified as Http

import Network.HTTP.Req.Conduit

main :: IO ()
main =
  defaultMain
    "bench/bench.record"
    [ group "request" $
        [bench name (streamingRequest xs) | (name, xs) <- bodies]
          <> [bench "empty chunks" (streamingRequest withEmptyChunks)],
      group "response" $
        [bench name (streamingResponse xs) | (name, xs) <- bodies]
    ]

-- | Bodies of 1 MiB in chunks of every size, and an empty one, by name.
bodies :: [(String, [ByteString])]
bodies =
  [ ("no chunks", []),
    ("one chunk", [B.replicate 1048576 0]),
    ("16 chunks", replicate 16 (B.replicate 65536 0)),
    ("1024 chunks", replicate 1024 (B.replicate 1024 0))
  ]

-- | A body of 512 chunks of 1 KiB, each after an empty chunk, which a
-- source may yield although a body reader cannot.
withEmptyChunks :: [ByteString]
withEmptyChunks = concat (replicate 512 [B.empty, B.replicate 1024 0])

-- | Measure taking a streamed request body of the given chunks from its
-- popper 100 times.
streamingRequest :: [ByteString] -> Work
streamingRequest chunks =
  case getRequestBody (ReqBodySource size (CL.sourceList chunks)) of
    L.RequestBodyStream n givesPopper
      | n == size -> nfIO (replicateM_ 100 (givesPopper drain))
    _ -> error "the request body is not streamed with its size"
  where
    size = fromIntegral (sum (B.length <$> chunks))
    drain popper = do
      chunk <- popper
      if B.null chunk then return () else drain popper

-- | Measure streaming 100 response bodies of the given chunks.
streamingResponse :: [ByteString] -> Work
streamingResponse chunks =
  withSetupWhnf (replicateM 100 (newIORef chunks >>= evaluate . response)) $
    nfIO . traverse (runConduit . (.| total) . responseBodySource)
  where
    total = CL.fold (\n chunk -> n + B.length chunk) 0
    {-# INLINE total #-}

-- | A response whose body reader yields the chunks that the reference
-- holds.
response :: IORef [ByteString] -> L.Response L.BodyReader
response ref =
  LI.Response
    { LI.responseStatus = Http.status200,
      LI.responseVersion = Http.http11,
      LI.responseHeaders = [],
      LI.responseBody =
        atomicModifyIORef' ref $ \case
          [] -> ([], B.empty)
          chunk : rest -> (rest, chunk),
      LI.responseCookieJar = L.createCookieJar [],
      LI.responseClose' = LI.ResponseClose (return ()),
      LI.responseOriginalRequest = L.defaultRequest,
      LI.responseEarlyHints = []
    }
