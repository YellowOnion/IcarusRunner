{-# LANGUAGE OverloadedStrings #-}

module VDF ( Value(..), doc, lookupPath, test ) where

import Data.Char (isSpace)
import Data.Void (Void)
import Control.Monad
import Text.Megaparsec hiding (token)
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L

import qualified Data.Text as T
import qualified Data.Text.IO as T

import System.IO
import System.Environment

type Parser = Parsec Void T.Text

data Value
  = Str T.Text
  | Node [(T.Text, Value)]   -- assoc list: preserves order AND duplicate keys
  deriving (Show, Eq)

-- | Path lookup: ["AppState", "UserConfig", "language"]
lookupPath :: [T.Text] -> [(T.Text, Value)] -> Maybe Value
lookupPath []     _  = Nothing
lookupPath [k]    fs = lookup k fs
lookupPath (k:ks) fs = case lookup k fs of
  Just (Node sub) -> lookupPath ks sub
  _               -> Nothing

--------------------------------------------------------------------------------
-- Lexer
--------------------------------------------------------------------------------

--  whitespace includes tabs; // line comments are common in gameinfo.txt
sc :: Parser ()
sc = L.space space1 (L.skipLineComment "//") empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

symbol :: T.Text -> Parser ()
symbol = void . L.symbol sc

-- | Quoted string: handles \" \\ \n \t \r via charLiteral
vdfString :: Parser T.Text
vdfString = lexeme (char '"' *> (mconcat <$> manyTill charLiteralT (char '"')))
  where
    charLiteralT :: Parser T.Text
    charLiteralT = T.singleton <$> L.charLiteral

-- | Bare (unquoted) token: anything up to whitespace, brace, quote, or bracket.
--   Needed for old Steam2 . files and lenient gameinfo.txt parsing.
bareToken :: Parser T.Text
bareToken = lexeme (takeWhile1P Nothing ok)
  where ok c = not (isSpace c) && c `notElem` ("{}\"[]" :: String)

-- | A key or value: quoted or bare.
token :: Parser T.Text
token = vdfString <|> bareToken

-- | KeyValues conditionals like [$WIN32] or [!$OSX] — discarded here.
skipConditions :: Parser ()
skipConditions = skipMany $ lexeme (char '[' *> void (takeWhile1P Nothing (/= ']')) <* char ']')

--------------------------------------------------------------------------------
-- Parser
--------------------------------------------------------------------------------

-- | One pair:  "key" "value"   |   "key" bareValue   |   "name" { ... }
--   [conditionals] are tolerated in either position.
field :: Parser (T.Text, Value)
field = do
  k <- token
  skipConditions
  v <- (Node <$> objectBody) <|> (Str <$> token)
  skipConditions
  pure (k, v)

objectBody :: Parser [(T.Text, Value)]
objectBody = symbol "{" *> many field <* symbol "}"

-- | Whole document. 'many field' covers BOTH top-level styles:
--   "Root" { ... } parses as one field with a Node value,
--   flat Steam2 files parse as several scalar fields.
doc :: Parser [(T.Text, Value)]
doc = sc *> many field <* eof

printSucc :: T.Text -> IO ()
printSucc = T.putStr
printError :: T.Text -> IO ()
printError = T.hPutStr stderr

test :: IO ()
test = do
  args <- (map T.pack) <$> getArgs
  contents <- T.getContents
  case parse doc "appmanifest.acf" contents of
    Left  err -> putStrLn (errorBundlePretty err)
    Right doc -> do
      case lookupPath args doc of
        Nothing -> printError "Can't find the path"
        Just v -> case v of
          Str s -> printSucc s >> putStrLn ""
          Node _ -> printSucc $ "TODO RENDER"
