{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Exception (bracket, finally)
import Control.Monad (unless)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy.Char8 as B
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf)
import Network.Gitit.Plugin.ClaferWiki.Compiler
import System.Directory (getPermissions, setPermissions, executable, removeFile, getTemporaryDirectory)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO (hClose, hPutStr, openTempFile)

assert :: String -> Bool -> IO ()
assert name condition = unless condition $ fail name

response :: Int -> Bool -> [String] -> String
response version ok fragments = B.unpack $ encode $ object
    [ "version" .= version, "ok" .= ok, "fragments" .= fragments
    , "document" .= ("<html>model</html>" :: String), "statistics" .= ("stats" :: String)
    , "graph" .= ("digraph model {}" :: String), "cvlgraph" .= ("digraph model {}" :: String)
    , "css" .= (".error {color:red}" :: String) ]

withCompiler :: FilePath -> IO a -> IO a
withCompiler path action = bracket (lookupEnv "CLAFERC") restore $ \_ -> do
    setEnv "CLAFERC" path
    action
  where
    restore Nothing = unsetEnv "CLAFERC"
    restore (Just original) = setEnv "CLAFERC" original

-- Fake subprocesses exercise transport errors independently of Java.
withScript :: String -> IO a -> IO a
withScript script action = do
    directory <- getTemporaryDirectory
    (path, handle) <- openTempFile directory "claferwiki-compiler-test"
    hPutStr handle $ "#!/bin/sh\ncat >/dev/null\n" ++ script
    hClose handle
    permissions <- getPermissions path
    setPermissions path permissions { executable = True }
    withCompiler path action `finally` removeFile path

main :: IO ()
main = do
    let valid = response 1 True ["<div>A</div>", "<div>B</div>"]
    assert "version 1 response decodes" $ isRight $ decodeRendered 2 valid
    assert "unknown protocol version is refused" $ isLeft $ decodeRendered 2 $ response 2 True ["A", "B"]
    assert "lost page fragments are refused" $ isLeft $ decodeRendered 3 valid
    assert "malformed output is refused" $ isLeft $ decodeRendered 2 "not JSON"
    withScript ("cat <<'JSON'\n" ++ valid ++ "\nJSON\n") $ do
        result <- compileFragments ["A", "B"]
        assert "subprocess response accepted" $ renderedOk result
    withScript ("cat <<'JSON'\n" ++ response 1 False ["error", "B"] ++ "\nJSON\nexit 1\n") $ do
        result <- compileFragments ["bad", "B"]
        assert "model errors retain compiler HTML" $ not (renderedOk result) && renderedFragments result == ["error", "B"]
    withScript ("cat <<'JSON'\n" ++ valid ++ "\nJSON\nexit 1\n") $ do
        result <- compileFragments ["A", "B"]
        assert "inconsistent status rejected" $ not (renderedOk result)
    withScript "echo not-json\n" $ do
        result <- compileFragments ["<script>", "B"]
        assert "transport error preserves escaped source" $ length (renderedFragments result) == 2
            && "&lt;script&gt;" `isInfixOf` (renderedFragments result !! 0)
            && not ("<script>" `isInfixOf` renderedDocument result)
    withCompiler "/missing-claferwiki-test-compiler" $ do
        result <- compileFragments ["A", "B"]
        assert "missing compiler has visible errors in all blocks" $ not (renderedOk result)
            && all ("Cannot run" `isInfixOf`) (renderedFragments result)
    graph <- renderDot ""
    assert "no graph for invalid model" $ null graph

    -- Set CLAFERC to the Java launcher to include actual compiler integration.
    java <- lookupEnv "CLAFERC"
    case java of
        Nothing -> putStrLn "Adapter checks passed; set CLAFERC to include Java integration."
        Just _ -> do
            result <- compileFragments ["a : A", "abstract A", ""]
            assert "Java compiles forward references across blocks" $ renderedOk result
                && length (renderedFragments result) == 3
                && "href=\"#A\"" `isInfixOf` (renderedFragments result !! 0)
                && "id=\"A\"" `isInfixOf` (renderedFragments result !! 1)
            assert "Java returns standalone download and CSS" $ "<!DOCTYPE html>" `isInfixOf` renderedDocument result
                && not (null $ renderedCss result)
            mapM_ (\dot -> renderDot dot >>= assert "Java DOT renders as SVG" . isInfixOf "<svg")
                [renderedGraph result, renderedCVLGraph result]
            broken <- compileFragments ["A", "[ missing ]", ""]
            assert "Java errors are attached to the right block" $ not (renderedOk broken)
                && length (renderedFragments broken) == 3
                && "class=\"error\"" `isInfixOf` (renderedFragments broken !! 1)
            assert "Java invalid models have no graph" $ null $ renderedGraph broken
            unicode <- compileFragments ["// résumé\na -> string = \"café\""]
            assert "UTF-8 is independent of the server locale" $ renderedOk unicode
                && "résumé" `isInfixOf` renderedDocument unicode
            unicodeComment <- compileFragments ["// λ 😀\nA"]
            assert "Unicode comments compile and preserve their source" $ renderedOk unicodeComment
                && "λ 😀" `isInfixOf` renderedDocument unicodeComment
            unicodeError <- compileFragments ["// λ 😀\nA : Missing"]
            assert "native diagnostics preserve Unicode source" $ not (renderedOk unicodeError)
                && "λ 😀" `isInfixOf` renderedDocument unicodeError
                && "Missing" `isInfixOf` renderedDocument unicodeError
            putStrLn "Adapter and Java integration checks passed."
