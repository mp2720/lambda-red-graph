{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

module Lambda (Term (..), termPPDeBruijn, termPPNamedVerbose, termPPNamed, termParser) where

import Control.Applicative (some, (<|>))
import Data.Foldable (Foldable (foldl'))
import Data.List (elemIndex, singleton)
import Numeric.Natural (Natural)
import Parser.Char (CharParser, char)
import Parser.Combinators (satisfy, try)

data Term e
  = -- | De Bruijn index. Variable occurrence is free iff index is non-zero.
    Var Natural
  | App (Term e) (Term e)
  | Abs (Term e)
  | Ext e
  deriving (Show, Eq)

termPPDeBruijn :: (e -> String) -> Term e -> String
termPPDeBruijn ppExt = s
  where
    s (Var idx) = escapeName $ show idx
    s (App n m) = "(" ++ s n ++ s m ++ ")"
    s (Abs n) = "(λ" ++ s n ++ ")"
    s (Ext e) = escapeName $ ppExt e

-- FIXME: named pp output example: Kba -> (/c.b)a -> a (misleading)
-- The same reduction output by 'termPPDeBruijn': ((K0)1) -> ((/1)1) -> 0

termPPNamedVerbose :: (e -> String) -> Term e -> String
termPPNamedVerbose ppExt t = s t 0
  where
    s (Var idx) lv = varIdxToName (lv + minIdx - idx)
    s (App n m) lv = "(" ++ s n lv ++ s m lv ++ ")"
    s (Abs n) lv = "(λ" ++ varIdxToName (lv + minIdx + 1) ++ "." ++ s n (lv + 1) ++ ")"
    s (Ext e) _ = escapeName $ ppExt e

    minIdx = minVarIdx t

termPPNamed :: (e -> String) -> Term e -> String
termPPNamed ppExt t = pp t 0 False
  where
    pp (Var idx) lv _ = varIdxToName (lv + minIdx - idx)
    pp (App n m) lv r = par $ pp n lv False ++ pp m lv True
      where
        par s
          | r = "(" ++ s ++ ")"
          | otherwise = s
    pp n@(Abs _) lv _ = "(λ" ++ ppAbs n lv ++ ")"
    pp (Ext e) _ _ = escapeName $ ppExt e

    ppAbs (Abs n) lv = varIdxToName (lv + minIdx + 1) ++ ppAbs n (lv + 1)
    ppAbs n lv = "." ++ pp n lv False

    minIdx = minVarIdx t

minVarIdx :: Term e -> Natural
minVarIdx t = fromIntegral $ -(min (f t 0) 0)
  where
    f :: Term e -> Int -> Int
    f (Var idx) lv = fromIntegral lv - fromIntegral idx
    f (App n m) lv = min (f n lv) (f m lv)
    f (Abs n) lv = f n (lv + 1)
    f (Ext _) _ = 0

escapeName :: String -> String
escapeName s
  | length s == 1 = s
  | otherwise = "`" ++ s ++ "`"

varIdxToName :: Natural -> String
varIdxToName = escapeName . reverse . f . fromIntegral
  where
    f idx =
      alphabet !! (idx `mod` m)
        : if idx `div` m == 0
          then []
          else f (idx `div` m)
    alphabet = ['a' .. 'z']
    m = length alphabet

type Rule e =
  -- | Bounds
  [String] ->
  -- | Reversed free vars
  [String] ->
  -- | Parsed is (reversed free vars, term)
  CharParser ([String], Term e)

termParser :: forall e. CharParser e -> CharParser (Term e)
termParser ext = snd <$> term [] []
  where
    term :: Rule e
    term bs fs = do
      -- Since application is left-associative (and it seems like it's impossible to construct
      -- an LL grammar that produces left-assoc trees), we need to collect all args at first,
      -- then construct a left-assoc tree of applications.
      (fs1, f) <- term' bs fs
      (fs2, as) <- args bs fs1
      return (fs2, foldl' App f as)
      where
        args aBs aFs = more <|> pure (aFs, [])
          where
            more = do
              (aFs1, t) <- term' aBs aFs
              (aFs2, ts) <- args aBs aFs1
              return (aFs2, t : ts)

    term' :: Rule e
    term' bs fs =
      (\t -> (fs, Ext t)) <$> try ext
        <|> (char '(' *> term bs fs <* char ')')
        <|> lamAbs bs fs
        <|> var bs fs

    lamAbs :: Rule e
    lamAbs boundVars freeVars =
      (char '/' <|> char '\\' <|> char 'λ') *> a boundVars freeVars
      where
        a bs fs =
          char '.' *> term bs fs <|> do
            v <- varIdent
            (fs1, n) <- a (v : bs) fs
            return (fs1, Abs n)

    var :: Rule e
    var bs fs = do
      v <- varIdent
      -- In case `v` is a free var
      let (fvFs, fvIdx) = case v `elemIndex` fs of
            Just idx -> (fs, length fs - idx - 1)
            Nothing -> (v : fs, length fs)
      return $ case v `elemIndex` bs of
        Just bvIdx -> (fs, Var $ fromIntegral bvIdx)
        Nothing -> (fvFs, Var $ fromIntegral $ fvIdx + absLevel)
      where
        absLevel = length bs

    varIdent =
      (singleton <$> pc)
        <|> char '`' *> some pc <* char '`'
      where
        pc = satisfy (`elem` ['a' .. 'z'])
