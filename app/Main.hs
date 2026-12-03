module Main (main) where

import Control.Monad (when)
import Control.Monad.Reader (runReader)
import Data.Text (pack)
import Parser.Parser (cst)
import Semantics.Operational (bigStep, runBigStep)
import Semantics.Test qualified
import Syntax.Abstract (prettyPrint)
import Syntax.Concrete (emptyRankCtx)
import Syntax.Test qualified
import Syntax.Transformer (transform)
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
    ["run", fname] -> runFile False fname
    ["debug", fname] -> runFile True fname
    _ -> do
      name <- getProgName
      hPutStrLn stderr $ "usage: \n\t" ++ name ++ " test\n\t" ++ name ++ " run <filename>\n\t" ++ name ++ " debug <filename>"

runFile :: Bool -> String -> IO ()
runFile debug fname = do
  when debug $ putStr "Reading file..."
  fileData <- readFile fname
  when debug $ putStr "Parsing data.."
  tree <- case runReader (P.runParserT cst fname (pack fileData)) emptyRankCtx of
    Right tree -> return tree
    Left err -> do
      let errMsg = P.errorBundlePretty err
      hPutStrLn stderr errMsg
      exitFailure
  when debug $ putStr "Transforming to AST..."
  ast <- case transform tree of
    Right ast -> return ast
    Left err -> do
      hPrint stderr err
      exitFailure
  when debug $ putStr "Running..."
  (result, _) <- case runBigStep $ bigStep ast of
    Right v -> return v
    Left err -> do
      hPrint stderr err
      exitFailure
  when debug $ do
    putStrLn "Succes!"
    putStrLn $ "Concrete tree: " ++ show tree
    putStrLn $ "Abstract tree: " ++ show ast
    putStrLn $ "Result: " ++ show result
  putStrLn $ prettyPrint result
