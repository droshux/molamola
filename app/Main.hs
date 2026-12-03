module Main (main) where

import Control.Monad.Reader (runReader)
import Data.Text (pack)
import Debug.Trace (traceM)
import Parser.Parser (cst)
import Syntax.Transformer (transform)
import Semantics.Operational (bigStep, runBigStep)
import Semantics.Test qualified
import Syntax.Concrete (emptyRankCtx)
import Syntax.Test qualified
import System.Environment (getArgs, getProgName)
import System.Exit (exitFailure)
import System.IO (hPrint, hPutStrLn, stderr)
import Test.QuickCheck qualified as QC
import Text.Megaparsec qualified as P

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["test"] -> QC.quickCheck $ QC.conjoin [Syntax.Test.properties, Semantics.Test.properties]
    ["run", fname] -> do
      putStr "Reading file..."
      fileData <- readFile fname
      putStr "Parsing data.."
      tree <- case runReader (P.runParserT cst fname (pack fileData)) emptyRankCtx of
        Right tree -> return tree
        Left err -> do
          let errMsg = P.errorBundlePretty err
          hPutStrLn stderr errMsg
          exitFailure
      traceM $ show tree
      putStr "Transforming to AST..."
      ast <- case transform tree of
        Right ast -> return ast
        Left err -> do
          hPrint stderr err
          exitFailure
      traceM $ show ast
      putStr "Running..."
      (result, _) <- case runBigStep $ bigStep ast of
        Right v -> return v
        Left err -> do
          hPrint stderr err
          exitFailure
      putStrLn "Succes!"
      print result
    _ -> do
      name <- getProgName
      hPutStrLn stderr $ "usage: " ++ name ++ "test / " ++ name ++ " parse <filename>"
