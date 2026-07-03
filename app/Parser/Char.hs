{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeFamilies #-}

module Parser.Char
  ( Loc (..),
    CharParserState (..),
    CharParser,
    runCharParserLoc,
    runCharParser,
    char,
    ignore,
  )
where

import Control.Applicative (Alternative (many, (<|>)))
import Data.Char (isSpace)
import Data.Function (on)
import Data.Functor (void)
import Parser.Combinators (Parser (runParser), State (Term, didAdvance, next), satisfy)

data Loc = Loc
  { lChar :: Int,
    line :: Int,
    col :: Int
  }
  deriving (Show)

instance Eq Loc where
  (==) = (==) `on` col

data CharParserState = CharParserState
  { parserInput :: String,
    parserLoc :: Loc
  }
  deriving (Show)

type CharParser = Parser CharParserState

runCharParserLoc :: CharParser a -> String -> Either Loc a
runCharParserLoc p s = case runParser p (CharParserState s (Loc 0 1 1)) of
  Left st -> Left $ parserLoc st
  Right (r, _) -> Right r

runCharParser :: CharParser a -> String -> Maybe a
runCharParser p s = case runCharParserLoc p s of
  Left _ -> Nothing
  Right r -> Just r

instance State CharParserState where
  type Term CharParserState = Char
  didAdvance = on (/=) parserLoc

  next state@CharParserState {parserInput = []} = (Nothing, state)
  next state@CharParserState {parserInput = (c : cs), parserLoc = Loc {lChar, line, col}} =
    ( Just c,
      state {parserInput = cs, parserLoc = Loc nextLocChar (nextLine c) (nextCol c)}
    )
    where
      nextLocChar = lChar + 1

      nextLine '\n' = line + 1
      nextLine _ = line

      nextCol '\n' = 1
      nextCol '\t' = (col `div` tabsize + 1) * tabsize
      nextCol _ = col + 1

      tabsize = 8

char :: Char -> CharParser Char
char c = satisfy (== c)

ignore :: CharParser ()
ignore = void $ many (ws <|> comment)
  where
    ws = void (satisfy isSpace)
    comment = void (char '#' *> many (satisfy (/= '\n')) *> char '\n')
