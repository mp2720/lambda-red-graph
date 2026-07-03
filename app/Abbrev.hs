module Abbrev
  ( Abbrev (..),
    AbbrevDefs (AbbrevDefs),
    emptyAbbrevDefs,
    abbrevTermParser,
    abbrevPP,
    expandAbbrevs,
    foldAbbrevs,
  )
where

import Control.Applicative (many, (<|>))
import Data.List (singleton)
import Data.Void (Void, absurd)
import Lambda (Term (..), termParser)
import Parser.Char (CharParser, char, ignore)
import Parser.Combinators (eof, failParser, satisfy, try)

data Abbrev = Abbrev String (Term Abbrev)

data AbbrevDefs = AbbrevDefs
  { lookupByName :: String -> Maybe Abbrev,
    lookupByTerm :: Term Void -> Maybe Abbrev
  }

emptyAbbrevDefs :: AbbrevDefs
emptyAbbrevDefs = AbbrevDefs (const Nothing) (const Nothing)

-- | Parses a lambda term (with abbreviations) which is preceeded by abbreviation definitions.
-- Example: @W=\x.xx I=\x.x I(WW) # a comment@.
abbrevTermParser :: AbbrevDefs -> CharParser (AbbrevDefs, Term Abbrev)
abbrevTermParser d = do
  d1 <- abbrevDefsParser d
  term <- ignore *> termParser (abbrevParser d1) <* ignore <* eof
  return (d1, term)

abbrevPP :: Abbrev -> String
abbrevPP (Abbrev name _) = name

abbrevDefsParser :: AbbrevDefs -> CharParser AbbrevDefs
abbrevDefsParser = defs
  where
    defs d = more d <|> pure d
    more d = do
      s <- try (ign (abbrevIdent False) <* ign (char '='))
      lam <- ign $ termParser $ abbrevParser d
      let nextLookupByName ident
            | ident == s = Just $ Abbrev s lam
            | otherwise = lookupByName d ident
      let nextLookupByTerm term
            | term == expandAbbrevs lam = Just $ Abbrev s lam
            | otherwise = lookupByTerm d term
      defs $ AbbrevDefs nextLookupByName nextLookupByTerm

    ign p = ignore *> p <* ignore

abbrevParser :: AbbrevDefs -> CharParser Abbrev
abbrevParser d = do
  s <- abbrevIdent True
  maybe failParser pure (lookupByName d s)

abbrevIdent :: Bool -> CharParser String
abbrevIdent escaped =
  esc ((:) <$> firstChar <*> many nextChar)
    <|> (singleton <$> firstChar)
  where
    firstChar = satisfy (`elem` ['A' .. 'Z'])
    nextChar = firstChar <|> satisfy (`elem` ['a' .. 'z'] ++ ['0' .. '9'])
    esc p
      | escaped = char '`' *> p <* char '`'
      | otherwise = p

expandAbbrevs :: Term Abbrev -> Term Void
expandAbbrevs (Ext (Abbrev _ a)) = expandAbbrevs a
expandAbbrevs (Var idx) = Var idx
expandAbbrevs (App n m) = App (expandAbbrevs n) (expandAbbrevs m)
expandAbbrevs (Abs n) = Abs (expandAbbrevs n)

foldAbbrevs :: AbbrevDefs -> Term Void -> Term Abbrev
foldAbbrevs d lam = case lookupByTerm d lam of
  Just a -> Ext a
  Nothing -> rec lam
  where
    rec (Var idx) = Var idx
    rec (App n m) = App (foldAbbrevs d n) (foldAbbrevs d m)
    rec (Abs n) = Abs (foldAbbrevs d n)
    rec (Ext e) = absurd e
