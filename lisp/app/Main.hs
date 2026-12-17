module Main (main) where

import qualified AST
import Diagnostics (Diagn(..))
import qualified SSA
import SSA.PrettyPrint (prettyPrint)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, readFile', stderr)
import System.IO.Error (ioeGetErrorString, tryIOError)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [path] -> compileFile path
    _ -> do
      hPutStrLn stderr "usage: lisp FILE"
      exitFailure

compileFile :: FilePath -> IO ()
compileFile path = do
  input <- tryIOError (readFile' path)
  case input of
    Left err -> do
      hPutStrLn stderr $ path ++ ": " ++ ioeGetErrorString err
      exitFailure
    Right source -> do
      let (body, diagnostics) = AST.parse source
      mapM_ (report path) diagnostics
      case body of
        Nothing -> exitFailure
        Just ast -> do
          let (program, loweringDiagnostics) = SSA.walk ast
          mapM_ (report path) loweringDiagnostics
          case program of
            Nothing -> exitFailure
            Just ssa -> putStr $ prettyPrint ssa

report :: FilePath -> Diagn -> IO ()
report path diagnostic =
  let (pos, severity, message) = case diagnostic of
        DErr p text -> (p, "error", text)
        DWarn p text -> (p, "warning", text)
  in hPutStrLn stderr $ path ++ ":" ++ show pos ++ ": " ++ severity ++ ": " ++ message
