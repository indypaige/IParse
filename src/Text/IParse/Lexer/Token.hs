module Text.IParse.Lexer.Token where

import qualified Data.Vector as Vector
import Data.Vector (Vector)
import Text.IParse.Cursor
import Text.IParse.Stream
import Text.IParse.Span
import Text.IParse.Diag
import Data.Text (Text)
import Data.Bifunctor
import Text.IParse

data Token = Token TokenTree Span
  deriving ( Show
           , Ord
           , Eq
           )

data Delim
  = Parens
  | Braces
  | Square
  | Quotes
  | Single
  deriving ( Show
           , Ord
           , Eq
           )

data TokenTree
  = Group Delim (Cursor Tokens)
  | Glyph Glyph
  | Ident Text
  deriving ( Show
           , Ord
           , Eq
           )

data Glyph
  = Number Integer
  | Backslash
  | Backtick
  | Question
  | Percent
  | Dollar
  | Space
  | Slash
  | Comma
  | Colon
  | Pound
  | Caret
  | Minus
  | Tilde
  | Line
  | Semi
  | Plus
  | Star
  | Bang
  | Dot
  | And
  | At
  | Eq
  | Lt
  | Gt
  | Or
  deriving ( Show
           , Ord
           , Eq
           )

newtype Tokens = Tokens (Vector Token)
  deriving ( Show
           , Ord
           , Eq
           )

instance Stream Tokens where
  type Item Tokens = Token

  length (Token _ (Span lo hi)) = hi - lo
  uncons (Tokens vec)           = second Tokens <$> Vector.uncons vec

  taking n (Tokens vec)         = Tokens (Vector.fromList (f n (Vector.toList vec)))
    where
      f n (x@(Token _ (Span lo hi)):xs)
        | n <= 0    = []
        | otherwise = x : f (n - (hi - lo)) xs

      f _ []        = []
  
  sizeof (Tokens vec)           = Vector.foldl' (\n (Token _ span) -> n + hi span - lo span) 0 vec
  spanof (Tokens vec)           = do
    (Token _ (Span lo _), _) <- Vector.uncons vec
    (_, Token _ (Span _ hi)) <- Vector.unsnoc vec
    pure (Span lo hi)

tt :: IParse k e (Cursor Tokens) TokenTree
tt = (\(Token tt _) -> tt) <$> token

is :: Diag e => (TokenTree -> Bool) -> IParse k e (Cursor Tokens) Token
is f = satisfy (\(Token tt _) -> f tt)

isNumber :: TokenTree -> Bool
isNumber (Glyph (Number _)) = True
isNumber _                  = False

glyph :: Diag e => (Glyph -> Bool) -> IParse k e (Cursor Tokens) Token
glyph f = is \case
  Glyph g -> f g
  _       -> False

withGlyph :: (Glyph -> Bool) -> Token -> Bool
withGlyph f (Token (Glyph g) _) = f g
withGlyph f _                   = False
