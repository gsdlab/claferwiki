{-# LANGUAGE OverloadedStrings #-}
-- | The versioned Java presentation protocol. This module has no Gitit or
-- Haskell Clafer compiler dependency and can be tested independently.
module Network.Gitit.Plugin.ClaferWiki.Compiler
    ( Rendered(..), compileFragments, decodeRendered, renderDot, escapeHtml ) where

import Control.Exception (throwIO, try)
import Control.Concurrent.Async (withAsync, wait)
import Data.Aeson (FromJSON(..), eitherDecodeStrict', withObject, (.:))
import qualified Data.ByteString as B
import Data.List (intercalate)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import GHC.IO.Exception (IOErrorType (ResourceVanished), IOException (..))
import System.Environment (lookupEnv)
import System.Exit (ExitCode(..))
import System.IO (hClose)
import System.Process (proc, withCreateProcess, waitForProcess, CreateProcess(..), StdStream(..))
import System.Timeout (timeout)

data Rendered = Rendered
    { renderedOk :: Bool
    , renderedFragments :: [String]
    , renderedDocument :: String
    , renderedStatistics :: String
    , renderedGraph :: String
    , renderedCVLGraph :: String
    , renderedCss :: String
    } deriving (Eq, Show)

instance FromJSON Rendered where
    parseJSON = withObject "Clafer rendering" $ \o -> do
        version <- o .: "version"
        if (version :: Int) /= 1 then fail "Unsupported claferc rendering protocol version" else pure ()
        Rendered <$> o .: "ok" <*> o .: "fragments" <*> o .: "document"
                 <*> o .: "statistics" <*> o .: "graph" <*> o .: "cvlgraph" <*> o .: "css"

decodeRendered :: Int -> String -> Either String Rendered
decodeRendered expected text = do
    result <- eitherDecodeStrict' $ T.encodeUtf8 $ T.pack text
    if length (renderedFragments result) /= expected
        then Left "claferc returned a different number of page fragments"
        else Right result

-- | One compiler invocation for the whole page. CLAFERC is an executable path,
-- never a shell command. Model errors return usable HTML with status 1.
compileFragments :: [String] -> IO Rendered
compileFragments fragments = do
    executable <- maybe "claferc" (\p -> if null p then "claferc" else p) <$> lookupEnv "CLAFERC"
    response <- run executable ["--wiki"] $ intercalate "//# FRAGMENT\n" $ map endLine fragments
    return $ case response of
        Left message -> failed fragments message
        Right (status, output, errors) -> case status of
            ExitSuccess -> decoded True output
            ExitFailure 1 -> decoded False output
            ExitFailure code -> failed fragments $ "claferc failed" ++ if null errors then " (exit " ++ show code ++ ")" else ": " ++ errors
  where
    endLine text = if null text || last text /= '\n' then text ++ "\n" else text
    decoded ok output = case decodeRendered (length fragments) output of
        Left message -> failed fragments $ "Invalid claferc response: " ++ message
        Right result | renderedOk result == ok -> result
                     | otherwise -> failed fragments "claferc returned inconsistent status and rendering"

failed :: [String] -> String -> Rendered
failed fragments message = Rendered False html document "" "" "" ""
  where
    html = map (\source -> "<div class=\"error\">" ++ escapeHtml message ++ "</div><pre>"
                       ++ escapeHtml source ++ "</pre>") fragments
    document = "<!DOCTYPE html><html><head><meta charset=\"UTF-8\"><title>Clafer model</title></head><body>"
               ++ concat html ++ "</body></html>"

run :: FilePath -> [String] -> String -> IO (Either String (ExitCode, String, String))
run executable args input = do
    result <- timeout (60 * 1000000) (try (processUtf8 executable args input)
                                      :: IO (Either IOException (ExitCode, String, String)))
    return $ case result of
        Nothing -> Left $ executable ++ " timed out"
        Just (Left err) -> Left $ "Cannot run " ++ executable ++ ": " ++ show err
        Just (Right value) -> Right value

-- The protocol is UTF-8 regardless of the wiki server's locale. Drain both
-- output pipes while writing stdin so large pages cannot deadlock the process.
processUtf8 :: FilePath -> [String] -> String -> IO (ExitCode, String, String)
processUtf8 executable args input =
    withCreateProcess (proc executable args) { std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe } $
        \inputPipe outputPipe errorPipe child -> case (inputPipe, outputPipe, errorPipe) of
            (Just stdin, Just stdout, Just stderr) ->
                withAsync (B.hGetContents stdout) $ \output ->
                    withAsync (B.hGetContents stderr) $ \errors -> do
                        ignoreClosedPipe $ B.hPut stdin $ T.encodeUtf8 $ T.pack input
                        ignoreClosedPipe $ hClose stdin
                        status <- waitForProcess child
                        text <- wait output >>= decode
                        messages <- wait errors >>= decode
                        return (status, text, messages)
            _ -> ioError $ userError "Cannot open process pipes"
  where
    -- A tool may exit with an error before draining stdin; keep its exit code and stderr.
    ignoreClosedPipe :: IO () -> IO ()
    ignoreClosedPipe action = do
        r <- try action
        case r of
            Left err | ioe_type err == ResourceVanished -> return ()
                     | otherwise -> throwIO err
            Right () -> return ()
    decode bytes = case T.decodeUtf8' bytes of
        Left _ -> ioError $ userError "Process returned invalid UTF-8"
        Right text -> return $ T.unpack text

renderDot :: String -> IO String
renderDot "" = return ""
renderDot graph = do
    result <- run "dot" ["-Tsvg"] graph
    return $ case result of
        Right (ExitSuccess, svg, _) -> svg
        Right (ExitFailure code, _, errors) -> "<div class=\"error\">" ++ escapeHtml (if null errors then "dot failed (exit " ++ show code ++ ")" else errors) ++ "</div>"
        Left message -> "<div class=\"error\">" ++ escapeHtml message ++ "</div>"

escapeHtml :: String -> String
escapeHtml = concatMap escape
  where
    escape '&' = "&amp;"
    escape '<' = "&lt;"
    escape '>' = "&gt;"
    escape '"' = "&quot;"
    escape '\'' = "&#39;"
    escape c = [c]
