module Main where

import Abbrev (Abbrev (Abbrev), AbbrevDefs (AbbrevDefs), abbrevPP, abbrevTermParser, expandAbbrevs, foldAbbrevs)
import Control.Applicative (Alternative ((<|>)))
import Data.Foldable (asum)
import Data.List (elemIndex)
import Data.Maybe (catMaybes)
import Data.Void (Void, absurd)
import GHC.IO.Exception (ExitCode (ExitFailure))
import qualified Graphviz
import Lambda (Term (Abs, App, Var), termPPDeBruijn, termPPNamed)
import Numeric.Natural (Natural)
import Parser.Char (CharParser, char, runCharParser, runCharParserLoc)
import Parser.Combinators (mapTerm)
import Reduct (betaCompatibles)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (exitWith)
import System.IO (getContents', hPutStrLn, readFile', stderr)
import Text.Read (readMaybe)

data Flags = Flags
  { flagHelp :: Bool,
    flagMaxNodes :: Natural,
    flagDeBruijnIndexes :: Bool,
    flagFoldAbbrev :: Bool,
    flagChurchAbbrevs :: Bool,
    flagBarendregtAbbrevs :: Bool
  }
  deriving (Show)

parseArgs :: [String] -> Either String (Flags, [String])
parseArgs =
  p
    Flags
      { flagHelp = False,
        flagMaxNodes = 70,
        flagDeBruijnIndexes = False,
        flagFoldAbbrev = False,
        flagChurchAbbrevs = False,
        flagBarendregtAbbrevs = False
      }
    []
  where
    p f ps ("-h" : as) = p f {flagHelp = True} ps as
    p _ _ ["-n"] = Left "expected argument for -n flag"
    p f ps ("-n" : maxNodesStr : as) = case readMaybe maxNodesStr :: Maybe Natural of
      Nothing -> Left "invalid -n flag argument"
      Just v -> p f {flagMaxNodes = v} ps as
    p f ps ("-f" : as) = p f {flagFoldAbbrev = True} ps as
    p f ps ("-c" : as) = p f {flagChurchAbbrevs = True} ps as
    p f ps ("-B" : as) = p f {flagDeBruijnIndexes = True} ps as
    p f ps ("-b" : as) = p f {flagBarendregtAbbrevs = True} ps as
    p f ps ("--" : as) = Right (f, ps ++ as)
    p _ _ (flag@('-' : _) : _) = Left $ "unknown flag " ++ flag
    p f ps (pa : as) = p f (pa : ps) as
    p f ps [] = Right (f, ps)

exitWithError :: String -> IO a
exitWithError errMsg = do
  hPutStrLn stderr errMsg
  exitWith (ExitFailure 1)

churchEncodeNat :: Natural -> Term e
churchEncodeNat n = Abs $ Abs $ c n
  where
    c 0 = Var 0
    c k = App (Var 1) (c $ k - 1)

churchDecodeNat :: Term e -> Maybe Natural
churchDecodeNat (Abs (Abs t)) = r t
  where
    r :: Term e -> Maybe Natural
    r (Var 0) = Just 0
    r (App (Var 1) x) = (+ 1) <$> r x
    r _ = Nothing
churchDecodeNat _ = Nothing

barendregtEncodeNat :: Natural -> Term e
barendregtEncodeNat n = case n of
  0 -> Abs $ Var 0
  k -> Abs $ App (App (Var 0) false) (barendregtEncodeNat $ k - 1)
  where
    false = Abs $ Abs $ Var 0

barendregtDecodeNat :: Term e -> Maybe Natural
barendregtDecodeNat (Abs (Var 0)) = Just 0
barendregtDecodeNat (Abs (App (App (Var 0) (Abs (Abs (Var 0)))) t)) =
  (+ 1) <$> barendregtDecodeNat t
barendregtDecodeNat _ = Nothing

main :: IO ()
main = do
  argParseRes <- parseArgs <$> getArgs
  execPaths <- getExecutablePath
  (flags, posArgs) <- case argParseRes of
    Left errMsg -> exitWithError errMsg
    Right parsed -> pure parsed

  inputPath <- case posArgs of
    [x] -> pure $ Just x
    [] -> pure Nothing
    _ -> exitWithError "invalid use: too many positional args"

  exec execPaths flags inputPath
  where
    exec :: String -> Flags -> Maybe String -> IO ()
    exec execPath f inputPath
      | flagHelp f = do
          putStrLn (execPath ++ " [-h] [-g] [-n <max nodes>] [--] [<file path>]")
          putStrLn "    -h              Show help."
          putStrLn "    -n <max nodes>  Max nodes (70 by default)."
          putStrLn "    -B              Output terms in de Bruijn indexed representation."
          putStrLn "    -f              Fold abbreviations in output."
          putStrLn "    -c              Define Church numerals abbreviations."
          putStrLn "    -b              Define Barendregt numerals abbreviations."
      | otherwise = do
          (abbrevs, term) <- readInput inputPath >>= parseInput f
          let ppTermGraph
                | flagFoldAbbrev f = ppTerm abbrevPP . foldAbbrevs abbrevs
                | otherwise = ppTerm absurd
          putStrLn $
            Graphviz.digraph
              ppTermGraph
              (Just $ fromIntegral $ flagMaxNodes f)
              betaCompatibles
              (expandAbbrevs term)
      where
        ppTerm :: (e -> String) -> Term e -> String
        ppTerm
          | flagDeBruijnIndexes f = termPPDeBruijn
          | otherwise = termPPNamed

    readInput :: Maybe String -> IO String
    readInput Nothing = getContents'
    readInput (Just path) = readFile' path

    parseInput :: Flags -> String -> IO (AbbrevDefs, Term Abbrev)
    parseInput f source =
      case runCharParserLoc (abbrevTermParser $ builtinAbbrevs f) source of
        Left p -> do
          exitWithError $ "error at " ++ show p
        Right r -> pure r

    builtinAbbrevs :: Flags -> AbbrevDefs
    builtinAbbrevs f = AbbrevDefs byName byTerm
      where
        byName ident =
          asum $
            catMaybes
              [ if' (flagChurchAbbrevs f) (numeral (char 'C') churchEncodeNat ident),
                if' (flagBarendregtAbbrevs f) (numeral (char 'B') barendregtEncodeNat ident)
              ]
        byTerm t =
          asum $
            catMaybes
              [ if' (flagChurchAbbrevs f) (numeralRev "C" churchDecodeNat churchEncodeNat t),
                if' (flagBarendregtAbbrevs f) (numeralRev "B" barendregtDecodeNat barendregtEncodeNat t)
              ]

        numeral :: CharParser c -> (Natural -> Term Abbrev) -> String -> Maybe Abbrev
        numeral pref enc ident = Abbrev ident . enc <$> runCharParser (pref *> nat 0) ident

        numeralRev ::
          String ->
          (Term Void -> Maybe Natural) ->
          (Natural -> Term Abbrev) ->
          Term Void ->
          Maybe Abbrev
        numeralRev pref dec enc t = (\n -> Abbrev (pref ++ show n) (enc n)) <$> dec t

        if' :: Bool -> a -> Maybe a
        if' True a = Just a
        if' False _ = Nothing

        nat :: Natural -> CharParser Natural
        nat n = do
          d <- dig
          nat (n * 10 + d) <|> pure (n * 10 + d)
          where
            dig = fromIntegral <$> mapTerm (`elemIndex` ['0' .. '9'])
