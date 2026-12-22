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
withRawScript :: String -> IO a -> IO a
withRawScript script action = do
    directory <- getTemporaryDirectory
    (path, handle) <- openTempFile directory "claferwiki-compiler-test"
    hPutStr handle $ "#!/bin/sh\n" ++ script
    hClose handle
    permissions <- getPermissions path
    setPermissions path permissions { executable = True }
    withCompiler path action `finally` removeFile path

withScript :: String -> IO a -> IO a
withScript script = withRawScript ("cat >/dev/null\n" ++ script)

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
    withRawScript "echo early-stderr-failure >&2\nexit 2\n" $ do
        result <- compileFragments [replicate 150000 'a']
        assert "early exit preserves stderr instead of broken pipe" $ not (renderedOk result)
            && all ("early-stderr-failure" `isInfixOf`) (renderedFragments result)
    withCompiler "" $ do
        result <- compileFragments ["A"]
        assert "empty CLAFERC falls back to claferc" $
            not ("Cannot run :" `isInfixOf` concat (renderedFragments result))
    graph <- renderDot ""
    assert "no graph for invalid model" $ null graph
    -- the wiki's own clafer.css, which it keeps when it exists, styles the escapes (gsdlab/claferwiki#15)
    css <- readFile "static/css/clafer.css"
    assert "clafer.css styles the escapes" $ ".escape {" `isInfixOf` css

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
            escapes <- compileFragments ["A\n[alloy|\nfact { some r_A }\n|]", "[choco|// x|]"]
            assert "Java shows the escapes of the blocks as written" $ renderedOk escapes
                && "<pre class=\"escape\">[alloy|\nfact { some r_A }\n|]</pre>" `isInfixOf` (renderedFragments escapes !! 0)
                && "<pre class=\"escape\">[choco|// x|]</pre>" `isInfixOf` (renderedFragments escapes !! 1)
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
