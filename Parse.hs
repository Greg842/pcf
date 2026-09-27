module Parse where

import Text.Megaparsec
import Text.Megaparsec.Char
import Control.Monad.Combinators.Expr
import qualified Text.Megaparsec.Char.Lexer as L
import Data.Void

type Parser = Parsec Void String

data Expr = Variable String
          | Number Int
          | Add Expr Expr
          | Sub Expr Expr
          | Mul Expr Expr
          | Div Expr Expr
          | App Expr Expr
          | Fun String Expr
          | Fixfun String String Expr
          | Ifz Expr Expr Expr
          | Let String Expr Expr
          deriving (Show, Eq)

sc :: Parser ()
sc = L.space space1 empty empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

symbol :: String -> Parser String
symbol = L.symbol sc

keywords :: [String]
keywords = ["let", "in", "fun", "fixfun", "ifz", "then", "else"]

keyword :: Parser ()
keyword = choice [ string k *> notFollowedBy alphaNumChar | k <- keywords ]

variable :: Parser String
variable = lexeme $ do
    notFollowedBy keyword
    (:) <$> letterChar <*> many alphaNumChar

parens :: Parser a -> Parser a
parens = between (symbol "(") (symbol ")")

mainp :: Parser Expr
mainp = sc *> expr <* eof

expr :: Parser Expr
expr = letExpr
   <|> fixfunExpr
   <|> funExpr
   <|> ifzExpr
   <|> mathExpr

mathExpr :: Parser Expr
mathExpr = makeExprParser appExpr table

appExpr :: Parser Expr
appExpr = do
    terms <- some atom
    return $ foldl1 App terms

atom :: Parser Expr
atom = parens expr
   <|> Variable <$> variable
   <|> Number <$> lexeme L.decimal

term :: Parser Expr
term = parens expr
   <|> letExpr
   <|> fixfunExpr
   <|> funExpr
   <|> ifzExpr
   <|> Variable <$> variable
   <|> Number <$> lexeme L.decimal

letExpr :: Parser Expr
letExpr = do
    _ <- symbol "let"
    x <- variable
    _ <- symbol "="
    t <- expr
    _ <- symbol "in"
    u <- expr
    return $ Let x t u

fixfunExpr :: Parser Expr
fixfunExpr = do
    _ <- symbol "fixfun"
    f <- variable
    x <- variable
    _ <- symbol "->"
    t <- expr
    return $ Fixfun f x t

funExpr :: Parser Expr
funExpr = do
    _ <- symbol "fun"
    x <- variable
    _ <- symbol "->"
    t <- expr
    return $ Fun x t

ifzExpr :: Parser Expr
ifzExpr = do
    _ <- symbol "ifz"
    t <- expr
    _ <- symbol "then"
    u <- expr
    _ <- symbol "else"
    v <- expr
    return $ Ifz t u v

table :: [[Operator Parser Expr]]
table = [ [ InfixL (Mul <$ symbol "*")
          , InfixL (Div <$ symbol "/")
          ]
        , [ InfixL (Add <$ symbol "+")
          , InfixL (Sub <$ symbol "-")
          ]
        ]