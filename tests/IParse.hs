module IParse where

import Test.QuickCheck.Unicode (shrinkChar, string)
import qualified Text.IParse.Iterator as Iterator
import Test.Tasty.QuickCheck hiding (Success)
import qualified Data.Text as Text
import qualified Text.IParse as I
import Control.Applicative
import Data.Text (Text)
import Control.Monad
import Test.Tasty

type Parser a = I.Parse' (I.Result Int Int a) Int Text a

instance Arbitrary Text where
  arbitrary = Text.pack <$> string
  shrink    = map Text.pack . shrinkList shrinkChar . Text.unpack

parseT :: Text -> Parser a -> I.Result Int Int a
parseT s p = I.doParseCont p (I.Simple 0 s)

recognize :: Text -> Property
recognize s = parseT s (I.recognize I.token) === case Text.uncons s of
                                                   Nothing     -> I.Empty
                                                   Just (c, _) -> I.Success (Text.singleton c)

anyItemBut :: Fun Char Bool -> Text -> Property
anyItemBut (Fun _ f) s = p === case Text.uncons s of
                                 Nothing       -> I.Empty
                                 Just (c, _)
                                   | f c       -> I.Empty
                                   | otherwise -> I.Success (Text.singleton c)
  where
    p = parseT s (Text.singleton <$> I.anyItemBut f) 

thenNot :: Fun Char Bool -> Text -> Property
thenNot (Fun _ f) s = p === case Text.uncons s of
                              Nothing       -> I.Empty
                              Just (c, _)
                                | f c       -> I.Empty
                                | otherwise -> I.Success c
  where
    p = parseT s (I.thenNot f I.token)

takeWhile0 :: Fun Char Bool -> Text -> Property
takeWhile0 (Fun _ f) s = p === I.Success (Text.takeWhile f s)
  where
    p = parseT s (Text.pack <$> I.takeWhile f)

takeWhile1 :: Fun Char Bool -> Text -> Property
takeWhile1 (Fun _ f) s = p === case Text.uncons s of
                                 Nothing       -> I.Empty
                                 Just (c, _)
                                   | not (f c) -> I.Empty
                                   | otherwise -> I.Success (Text.pack (takeWhile f (Text.unpack s)))
  where
    p = parseT s (Text.pack <$> I.takeWhile1 f)

tokens :: Text -> Text -> Property
tokens expected s = p === if expected `Text.isPrefixOf` s
                          then I.Success expected
                          else I.Empty
  where
    p = parseT s (Text.pack <$> I.tokens (Text.unpack expected))

oneOf :: [Char] -> Text -> Property
oneOf choices s = p === case Text.uncons s of
                          Nothing              -> I.Empty
                          Just (c, _)
                            | c `elem` choices -> I.Success (Text.singleton c)
                            | otherwise        -> I.Empty
  where
    p = parseT s (Text.singleton <$> I.oneOf choices)

single :: Char -> Text -> Property
single c s = p === case Text.uncons s of
                     Nothing       -> I.Empty
                     Just (x, _)
                       | x == c    -> I.Success (Text.singleton x)
                       | otherwise -> I.Empty
  where
    p = parseT s (Text.singleton <$> I.single c)


range :: Text -> Property
range s = forAll genRange \(lo, hi) ->
                            let p = parseT s (Text.singleton <$> I.range lo hi) in
                            p === case Text.uncons s of
                                    Nothing                -> I.Empty
                                    Just (c, _)
                                      | lo <= c && c <= hi -> I.Success (Text.singleton c)
                                      | otherwise          -> I.Empty
  where
    genRange = do
      lo <- arbitrary
      hi <- choose (lo, maxBound)
      pure (lo, hi)


satisfy :: Fun Char Bool -> Text -> Property
satisfy (Fun _ f) s = p === case Text.uncons s of
                              Nothing     -> I.Empty
                              Just (c, _) -> if f c
                                             then I.Success (Text.singleton c)
                                             else I.Empty
  where
    p = parseT s (Text.singleton <$> I.satisfy f) 

spanned :: Text -> Property
spanned s
  | Text.null s = p === I.Empty
  | otherwise   = p === I.Success (Text.head s, I.Span 0 1)
  where
    p = parseT s (I.spanned I.token)

match s
  | Text.null s = p === I.Empty
  | otherwise   = p === I.Success (Text.take 1 s, Text.head s)
  where
    p = parseT s (I.match I.token)

token :: Text -> Property
token s
  | Text.null s = p === I.Empty
  | otherwise   = p === I.Success (Text.head s)
  where
    p = parseT s I.token

peek :: Text -> Property
peek s = p === case Text.uncons s of
                 Nothing     -> I.Empty
                 Just (c, _) -> I.Success (Text.singleton c)
  where
    p = parseT s (void I.peek *> (Text.singleton <$> I.token)) 

circ :: TestTree
circ = testGroup "circ" [ testProperty "withGrowth" wgrow
                        , testProperty "failGrowth" fgrow
                        , testProperty "noneGrowth" ngrow
                        ]
  where
    fgrow :: Text -> Property
    fgrow s = p === I.Success ()
      where
        p = parseT s (I.circ (\q -> pure () <|> (q *> I.failWith 0)))

    ngrow :: Text -> Property
    ngrow s = p === I.Success ()
      where
        p = parseT s (I.circ (const (pure ())))

    wgrow :: Text -> Property
    wgrow s = p === case Text.uncons s of
                  Nothing     -> I.Empty
                  Just (c, _) -> I.Success (s, c)
      where
        p = parseT s (I.match (I.circ (\q -> (q <* I.token) <|> I.token)))

tests :: TestTree
tests = testGroup "IParse" [ testProperty "anyItemBut" anyItemBut
                           , testProperty "takeWhile1" takeWhile1
                           , testProperty "takeWhile" takeWhile0
                           , testProperty "recognize" recognize
                           , testProperty "thenNot" thenNot
                           , testProperty "spanned" spanned
                           , testProperty "satisfy" satisfy
                           , testProperty "tokens" tokens
                           , testProperty "single" single
                           , testProperty "range" range
                           , testProperty "oneOf" oneOf
                           , testProperty "token" token
                           , testProperty "match" match
                           , testProperty "peek" peek
                           , circ
                           ]
