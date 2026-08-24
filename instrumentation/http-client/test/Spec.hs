{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Concurrent (forkIO, killThread)
import Control.Exception (SomeException, bracket, throwIO, try)
import Control.Monad (forever, replicateM_, void)
import Data.IORef
import Data.Maybe (isNothing)
import qualified Data.Text as T
import qualified Data.Vector as V
import Network.HTTP.Client (BodyReader, ManagerSettings (..), Request, defaultManagerSettings, httpLbs, newManager, parseRequest)
import Network.HTTP.Client.Internal (Response (..), ResponseClose (..))
import Network.HTTP.Types (http11, status200)
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import OpenTelemetry.Attributes (lookupAttribute)
import OpenTelemetry.Attributes.Attribute (Attribute (..), PrimitiveAttribute (..))
import OpenTelemetry.Attributes.Key (unkey)
import qualified OpenTelemetry.Context as Context
import OpenTelemetry.Context.ThreadLocal (getContext)
import OpenTelemetry.Exporter.InMemory.Metric (inMemoryMetricExporter)
import OpenTelemetry.Exporter.InMemory.Span (inMemoryListExporter)
import OpenTelemetry.Exporter.Metric (
  MetricExport (..),
  NumberValue (..),
  ResourceMetricsExport (..),
  ScopeMetricsExport (..),
  SumDataPoint (..),
 )
import OpenTelemetry.Metric (createMeterProvider, defaultSdkMeterProviderOptions, forceFlushMeterProvider, metricExporter)
import OpenTelemetry.Metric.Core (setGlobalMeterProvider)
import OpenTelemetry.Resource (emptyMaterializedResources)
import OpenTelemetry.Instrumentation.HttpClient.Raw
import qualified OpenTelemetry.SemanticConventions as SC
import OpenTelemetry.Trace.Core
import System.Environment (setEnv)
import Test.Hspec


main :: IO ()
main = do
  setEnv "OTEL_SEMCONV_STABILITY_OPT_IN" "http"
  hspec spec


withTestSpan :: T.Text -> (Context.Context -> Span -> IO a) -> IO (ImmutableSpan, a)
withTestSpan name action = do
  (processor, ref) <- inMemoryListExporter
  tp <- createTracerProvider [processor] emptyTracerProviderOptions
  setGlobalTracerProvider tp
  let tracer = makeTracer tp "test" tracerOptions
  s <- createSpan tracer Context.empty name (defaultSpanArguments {kind = Client})
  let ctx = Context.insertSpan s Context.empty
  result <- action ctx s
  endSpan s Nothing
  _ <- shutdownTracerProvider tp Nothing
  spans <- readIORef ref
  case spans of
    (clientSpan : _) -> pure (clientSpan, result)
    [] -> error "No spans recorded"


stubResponse :: Request -> Response BodyReader
stubResponse req =
  Response
    { responseStatus = status200
    , responseVersion = http11
    , responseHeaders = []
    , responseBody = pure ""
    , responseCookieJar = mempty
    , responseClose' = ResponseClose (pure ())
    , responseOriginalRequest = req
    , responseEarlyHints = []
    }


-- | Runs the manager hooks with a span opening and closing between them, and
-- reports the spans that were exported plus whether the context was restored.
withManagerHooks :: (ManagerSettings -> Request -> IO ()) -> IO ([T.Text], Bool)
withManagerHooks finish = do
  (processor, ref) <- inMemoryListExporter
  tp <- createTracerProvider [processor] emptyTracerProviderOptions
  setGlobalTracerProvider tp
  let tracer = makeTracer tp "test" tracerOptions
  settings <- instrumentManagerSettings httpClientInstrumentationConfig defaultManagerSettings
  req <- parseRequest "http://example.com/foo"
  ctxBefore <- getContext
  req' <- managerModifyRequest settings req
  inSpan tracer "interleaved" defaultSpanArguments (pure ())
  finish settings req'
  ctxAfter <- getContext
  _ <- shutdownTracerProvider tp Nothing
  recorded <- readIORef ref
  names <- traverse (fmap hotName . readIORef . spanHot) recorded
  pure (names, isNothing (Context.lookupSpan ctxAfter) == isNothing (Context.lookupSpan ctxBefore))


-- | Serves a canned 200 to each connection until stopped.
withStubServer :: (Int -> IO a) -> IO a
withStubServer use = bracket start stop (use . snd)
  where
    start = do
      sock <- socket AF_INET Stream defaultProtocol
      setSocketOption sock ReuseAddr 1
      bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
      listen sock 16
      addr <- getSocketName sock
      tid <- forkIO $ forever $ do
        (conn, _) <- accept sock
        _ <- recv conn 4096
        sendAll conn "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n"
        close conn
      let prt = case addr of
            SockAddrInet p _ -> fromIntegral p
            _ -> error "expected an IPv4 socket"
      pure ((sock, tid), prt)
    stop ((sock, tid), _) = killThread tid >> close sock


-- | Every exported @http.client.active_requests@ point.
activeRequestPoints :: [ResourceMetricsExport] -> [NumberValue]
activeRequestPoints exports =
  [ sumDataPointValue point
  | rme <- exports
  , sme <- V.toList (resourceMetricsScopes rme)
  , export@MetricExportSum {} <- V.toList (scopeMetricsExports sme)
  , mesName export == "http.client.active_requests"
  , point <- V.toList (mesSumPoints export)
  ]


-- | Runs @action@ against a manager with metrics on, returning the in-flight
-- counter as exported afterwards.
withRequestMetrics :: (ManagerSettings -> IO ()) -> IO [NumberValue]
withRequestMetrics action = do
  (exporter, ref) <- inMemoryMetricExporter
  (mp, _) <-
    createMeterProvider
      emptyMaterializedResources
      defaultSdkMeterProviderOptions {metricExporter = Just exporter}
  setGlobalMeterProvider mp
  settings <- instrumentManagerSettings httpClientInstrumentationConfig defaultManagerSettings
  action settings
  _ <- forceFlushMeterProvider mp Nothing
  activeRequestPoints <$> readIORef ref


spec :: Spec
spec = describe "HTTP client instrumentation" $ do
  describe "instrumentRequest" $ do
    it "sets span name to HTTP method (low cardinality)" $ do
      req <- parseRequest "http://example.com/users/123?q=test"
      (clientSpan, _) <- withTestSpan "HTTP" $ \ctx _s -> do
        _ <- instrumentRequest httpClientInstrumentationConfig ctx req
        pure ()
      hot <- readIORef (spanHot clientSpan)
      hotName hot `shouldBe` "GET"

    it "uses requestName override when provided" $ do
      req <- parseRequest "http://example.com/users/123"
      let conf = httpClientInstrumentationConfig {requestName = Just "custom-op"}
      (clientSpan, _) <- withTestSpan "HTTP" $ \ctx _s -> do
        _ <- instrumentRequest conf ctx req
        pure ()
      hot <- readIORef (spanHot clientSpan)
      hotName hot `shouldBe` "custom-op"

    it "sets http.request.method" $ do
      req <- parseRequest "POST http://example.com/api/data"
      (clientSpan, _) <- withTestSpan "HTTP" $ \ctx _s -> do
        _ <- instrumentRequest httpClientInstrumentationConfig ctx req
        pure ()
      hot <- readIORef (spanHot clientSpan)
      lookupAttribute (hotAttributes hot) (unkey SC.http_request_method)
        `shouldBe` Just (AttributeValue (TextAttribute "POST"))

    it "sets url.path" $ do
      req <- parseRequest "http://example.com/api/data"
      (clientSpan, _) <- withTestSpan "HTTP" $ \ctx _s -> do
        _ <- instrumentRequest httpClientInstrumentationConfig ctx req
        pure ()
      hot <- readIORef (spanHot clientSpan)
      lookupAttribute (hotAttributes hot) (unkey SC.url_path)
        `shouldBe` Just (AttributeValue (TextAttribute "/api/data"))

    it "sets server.address" $ do
      req <- parseRequest "http://example.com/test"
      (clientSpan, _) <- withTestSpan "HTTP" $ \ctx _s -> do
        _ <- instrumentRequest httpClientInstrumentationConfig ctx req
        pure ()
      hot <- readIORef (spanHot clientSpan)
      lookupAttribute (hotAttributes hot) (unkey SC.server_address)
        `shouldBe` Just (AttributeValue (TextAttribute "example.com"))

    it "sets server.port" $ do
      req <- parseRequest "http://example.com:8080/test"
      (clientSpan, _) <- withTestSpan "HTTP" $ \ctx _s -> do
        _ <- instrumentRequest httpClientInstrumentationConfig ctx req
        pure ()
      hot <- readIORef (spanHot clientSpan)
      lookupAttribute (hotAttributes hot) (unkey SC.server_port)
        `shouldBe` Just (AttributeValue (IntAttribute 8080))

    it "sets url.scheme to http" $ do
      req <- parseRequest "http://example.com/test"
      (clientSpan, _) <- withTestSpan "HTTP" $ \ctx _s -> do
        _ <- instrumentRequest httpClientInstrumentationConfig ctx req
        pure ()
      hot <- readIORef (spanHot clientSpan)
      lookupAttribute (hotAttributes hot) (unkey SC.url_scheme)
        `shouldBe` Just (AttributeValue (TextAttribute "http"))

  describe "instrumentManagerSettings" $ do
    it "ends the client span when a span ends between the hooks" $ do
      (names, _) <- withManagerHooks $ \settings req ->
        void $ managerModifyResponse settings (stubResponse req)
      names `shouldContain` ["GET"]

    it "restores the context when a span ends between the hooks" $ do
      (_, restored) <- withManagerHooks $ \settings req ->
        void $ managerModifyResponse settings (stubResponse req)
      restored `shouldBe` True

    it "ends the client span when the request throws" $ do
      (names, _) <- withManagerHooks $ \settings req ->
        void
          ( try (managerWrapException settings req (throwIO (userError "boom"))) ::
              IO (Either SomeException ())
          )
      names `shouldContain` ["GET"]

  describe "http.client.active_requests" $ do
    it "returns to zero after successful requests" $ do
      points <- withStubServer $ \prt ->
        withRequestMetrics $ \settings -> do
          manager <- newManager settings
          req <- parseRequest ("http://127.0.0.1:" <> show prt <> "/")
          replicateM_ 5 (void $ httpLbs req manager)
      points `shouldSatisfy` all (== IntNumber 0)
      points `shouldNotBe` []

    it "returns to zero after a connection failure" $ do
      points <- withRequestMetrics $ \settings -> do
        manager <- newManager settings
        req <- parseRequest "http://127.0.0.1:1/"
        void (try (void $ httpLbs req manager) :: IO (Either SomeException ()))
      points `shouldSatisfy` all (== IntNumber 0)
      points `shouldNotBe` []

