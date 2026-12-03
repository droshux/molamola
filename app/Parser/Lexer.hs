{-# LANGUAGE OverloadedStrings #-}

module Parser.Lexer (Parser, space, lexeme, float, rank, var, zilde, unaryOp, binaryOp, Error (..)) where

import Control.Monad (void)
import Control.Monad.Reader (Reader, ask)
import Data.List (elemIndex)
import Data.Text (Text)
import Syntax.Concrete (BinOp (..), RankCtx, RankNotFound (..), UnaryOp (..), Var (..), getRank)
import Syntax.Rank (Rank (..))
import Text.Megaparsec ((<|>))
import Text.Megaparsec qualified as P
import Text.Megaparsec.Char qualified as P
import Text.Megaparsec.Char.Lexer qualified as L

data Error
  = InvalidVariableChar Char
  | InvalidVariable RankNotFound
  deriving (Eq, Ord)

type Parser = P.ParsecT Error Text (Reader RankCtx)

space :: Parser ()
space =
  let lineComment = L.skipLineComment "NB."
      blockComment = L.skipBlockComment "/*" "*/" -- This block comment needs to change when we add *
   in L.space P.space1 lineComment blockComment

lexeme :: Parser a -> Parser a
lexeme = L.lexeme space

-- Unsigned
float :: Parser Float
float = P.try L.float <|> L.decimal

var :: Parser Var
var = do
  c <- P.lowerChar <|> P.char '@'
  i <- case elemIndex c "abcdefghijklmnopqrstuvwxyz" of
    Just i -> return $ Just $ fromIntegral i
    Nothing | c == '@' -> return Nothing
    Nothing | otherwise -> P.customFailure $ InvalidVariableChar c
  l <- fromIntegral . length <$> P.many (void $ P.char '\'')
  let out = Var {index = i, lift = l}
  ctx <- ask
  case getRank ctx out of
    Left err -> P.customFailure $ InvalidVariable err
    Right _ -> return out

rank :: Parser Rank
rank = Nat <$> P.try L.decimal <|> Syntax.Rank.Zilde <$ P.char '.'

unaryOp :: Parser UnaryOp
unaryOp =
  lexeme $
    P.choice
      [ Not <$ P.char '¬',
        Floor <$ P.char ';',
        Ceil <$ P.char ':',
        Neg <$ P.char '-'
      ]

binaryOp :: Parser BinOp
binaryOp =
  lexeme $
    P.choice $
      map
        h
        [ (Add, "+"),
          (Sub, "-"),
          (Mul, "*"),
          (Div, "%"),
          (Min, ";"),
          (Max, ":"),
          (Eq, "="),
          (NEq, "!="),
          (LEq, "<="),
          (GEq, ">="),
          (Gt, ">"),
          (Lt, "<"),
          (InfixApp, ",")
        ]
  where
    h (cons, char) = cons <$ P.string char

zilde :: Parser ()
zilde = lexeme $ void $ P.char '.'

instance P.ShowErrorComponent Error where
  showErrorComponent (InvalidVariableChar c) = "Character '" ++ [c] ++ "' is not a valid variable. Use a-z"
  showErrorComponent (InvalidVariable rankNotFound) = show rankNotFound
