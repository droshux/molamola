module Parser.Parser (cst) where

import Control.Applicative ((<|>))
import Control.Monad (void)
import Control.Monad.Reader (MonadReader (local))
import Parser.Lexer (Parser, binaryOp, float, lexeme, rank, space, unaryOp, var, zilde)
import Syntax.Concrete (CST (..), Function (..), within)
import Text.Megaparsec qualified as P
import Text.Megaparsec.Char qualified as P

cst :: Parser CST
cst = do
  space
  P.try operations <|> P.try ternary <|> cst'

cst' :: Parser CST
cst' =
  P.choice
    [ P.try $ U <$> unaryOp <*> cst', -- Allow applying unary operators (including in ties)
      P.try $ P.between (lexeme $ P.char '(') (lexeme $ P.char ')') cst, -- Brackets
      P.try $ Fix <$> P.between (lexeme $ P.char '[') (space *> lexeme (P.char ']')) cst,
      P.try $ Fun <$> function,
      P.try $ Zilde <$ zilde,
      P.try $ V <$> var,
      P.try $ F <$> float
    ]

ternary :: Parser CST
ternary = Ite <$> (lexeme (P.char '?') *> cst') <*> cst' <*> cst'

operations :: Parser CST
operations =
  do
    t <- lexeme withUnary
    ts <- operations'
    return $ ts t
  where
    operations' :: Parser (CST -> CST)
    operations' = P.option id $ do
      op <- binaryOp
      t <- withUnary
      ts <- operations'
      -- Right associativity
      return $ flip (B op) (ts t)

    withUnary :: Parser CST
    withUnary = P.try (U <$> unaryOp <*> operations) <|> application

application :: Parser CST
application = do
  t <- tie
  ts <- application'
  return $ ts t
  where
    application' :: Parser (CST -> CST)
    application' = P.option id $ do
      t <- lexeme tie
      ts <- application'
      -- Left associativity
      return $ ts . flip App t

tie :: Parser CST
tie = do
  t <- cst'
  ts <- tie'
  return $ ts t
  where
    tie' :: Parser (CST -> CST)
    tie' = P.option id $ do
      void $ P.char '_'
      t <- cst'
      ts <- tie'
      -- Right associativity (associativity of tie doesn't matter)
      return $ flip Tie (ts t)

-- Doesn't use CFG style because it needs to manage the local rank info
-- Technically that logic could be handled by the transformer, making out parser
-- monad simpler. But nah
-- It also lets us use manyTill
function :: Parser Function
function = do
  void $ lexeme $ P.char '{'
  rankInfo <- P.option [] (P.try $ P.manyTill (lexeme Parser.Lexer.rank) (lexeme $ P.char '|'))
  body <- local (within rankInfo) cst
  space <* lexeme (P.char '}')
  return $ Function rankInfo body
