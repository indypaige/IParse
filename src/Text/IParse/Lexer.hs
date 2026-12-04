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

type Lexer k e a = IParse k e (Cursor Text) a

between :: Diag e => Char -> Char -> Lexer k e (Cursor Tokens)
between l r = tchar l *> lexTill (== r) <* closing
  where
    closing = do
      (next, span) <- spanned peek
      case next of
        Nothing -> fatalWith (withSpan "unterminated delimiter" span)
        Just _  -> tchar r `orFatal` withSpan "mismatched delimiter" span

parens, braces, single, quotes, square :: Diag e => Lexer k e (Cursor Tokens)
single = between '\'' '\''
parens = between '(' ')'
braces = between '{' '}'
quotes = between '"' '"'
square = between '[' ']'

tokenTree :: Diag e => Lexer k e TokenTree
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
    parens' = Group Parens <$> parens
    single' = Group Single <$> single
    braces' = Group Braces <$> braces
    quotes' = Group Quotes <$> quotes
    square' = Group Square <$> square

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

token' :: Diag e => Lexer k e Token
token' = uncurry Token <$> spanned tokenTree

lexTill :: Diag e => (Char -> Bool) -> Lexer k e (Cursor Tokens)
lexTill f = do
  pos <- getPos
  tok <- Tokens . Vector.fromList <$> many (f `thenNot` token')
  csr <- withStream tok
  pure csr { cursorPos = pos }

lexer :: Diag e => Lexer k e (Cursor Tokens)
lexer = Tokens . Vector.fromList <$> many token' <* eof >>= withStream
