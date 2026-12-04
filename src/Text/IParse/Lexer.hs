module Text.IParse.Lexer where

import qualified Data.Vector as Vector
import Data.Char hiding (Space)
import Text.IParse.Lexer.Token
import Data.List (singleton)
import Control.Applicative
import Text.IParse.Cursor
import Text.IParse.Diag
import Text.IParse.Span
import Data.Text (Text)
import Control.Monad
import Data.Functor
import Text.IParse

data LexError
  = Unterminated Span
  | Located Text Span
  | Message Text
  deriving ( Show
           , Ord
           , Eq
           )

instance Diag LexError where
  withSpan = Located
  fromText = Message

type Lexer k a = IParse k LexError (Cursor Text) a

between :: Char -> Char -> Lexer k a -> Lexer k a
between l r p = tchar l *> p <* closing
  where
    closing = do
      pos <- getPos
      tchar r <|> fatalWith (Unterminated (Span pos pos))

parens, braces, single, quotes, square :: Lexer k a -> Lexer k a
single = between '\'' '\''
parens = between '(' ')'
braces = between '{' '}'
quotes = between '"' '"'
square = between '[' ']'

tokenTree :: Lexer k TokenTree
tokenTree = msum [ number
                 , ident
                 , glyph'
                 , line
                 , space
                 , parens'
                 , single'
                 , braces'
                 , quotes'
                 , square'
                 ]
  where
    parens' = Group Parens <$> parens (many token')
    single' = Group Single <$> single (many token')
    braces' = Group Braces <$> braces (many token')
    quotes' = Group Quotes <$> quotes (many token')
    square' = Group Square <$> square (many token')

    number  = Glyph
              . Number
              . foldl (\x y -> x*10+y) 0
              <$> some (read . singleton <$> satisfy isDigit)

    glyph'  = Glyph <$> glyph
      where
        glyph = token >>= \case
          '\\' -> pure Backslash
          '?'  -> pure Question
          '`'  -> pure Backtick
          '%'  -> pure Percent
          '$'  -> pure Dollar
          '^'  -> pure Caret
          '#'  -> pure Pound
          '~'  -> pure Tilde
          '-'  -> pure Minus
          '/'  -> pure Slash
          ':'  -> pure Colon
          ','  -> pure Comma
          ';'  -> pure Semi
          '+'  -> pure Plus
          '!'  -> pure Bang
          '*'  -> pure Star
          '&'  -> pure And
          '.'  -> pure Dot
          '@'  -> pure At
          '='  -> pure Eq
          '|'  -> pure Or
          '<'  -> pure Lt
          '>'  -> pure Gt
          _    -> empty

    line    = Glyph Line <$ some (tchar '\n')
    space   = Glyph Space <$ some (satisfy isSpace)

    ident   = Ident . fst <$> match ((alpha <|> us) >> many (alnum <|> us))
      where
        alpha = satisfy isAlpha
        alnum = satisfy isAlphaNum
        us    = tchar '_'

token' :: Lexer k Token
token' = uncurry Token <$> spanned tokenTree

lexer :: Lexer k Tokens
lexer = Tokens . Vector.fromList <$> many token' <* eof
