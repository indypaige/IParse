module Text.IParse.Char where

import Text.IParse.Stream hiding (length)
import Text.IParse.Iterator
import Text.IParse.Internal
import Control.Applicative
import Numeric (readHex)
import Text.IParse.Diag
import Control.Monad
import Data.Functor
import Data.Char

char :: (Iter f a, Item a ~ Char) => Char -> IParse k e e' (f a) (Item a)
char c = satisfy (== c)

alpha :: (Iter f a, Item a ~ Char) => IParse k e e' (f a) (Item a)
alpha = range 'a' 'z' <|> range 'A' 'Z'

digit :: (Iter f a, Item a ~ Char) => IParse k e e' (f a) (Item a)
digit = range '0' '9'

alnum :: (Iter f a, Item a ~ Char) => IParse k e e' (f a) (Item a)
alnum = alpha <|> digit

unicodeEscape :: (Iter f a, Item a ~ Char, Diag e')
              => IParse k e e' (f a) Char

unicodeEscape = do
  char 'u'
  char '{'
  (hex, span) <- spanned $ some (satisfy isHexDigit)

  when (length hex > 6) do
    fatalWith (diag "unicode escape must not exceed six digits" span)

  char '}'

  case readHex hex of
    [(n, "")] | n <= 0x10FFFF && not (n >= 0xD800 && n <= 0xDFFF)
                -> pure (chr n)
    _           -> fatalWith (diag "invalid unicode code point" span)

escapedChar :: (Iter f a, Item a ~ Char, Diag e')
            => IParse k e e' (f a) Char

escapedChar = char '\\' >> (unicodeEscape <|> m)
  where
    m = msum [ char 'n' $> '\n'
             , char 'r' $> '\r'
             , char 't' $> '\t'
             , char 'b' $> '\b'
             , char 'f' $> '\f'
             , char '\\'
             , char '/'
             , char '"'
             , char '\''
             ]

charLiteral :: (Iter f a, Item a ~ Char, Diag e')
            => IParse k e e' (f a) Char
charLiteral = char '\'' *> (escapedChar <|> satisfy (/= '\'')) <* char '\''

stringLiteral :: (Iter f a, Item a ~ Char, Diag e')
              => IParse k e e' (f a) String
stringLiteral = char '"' *> many (escapedChar <|> satisfy f) <* char '"'
  where
    f c = c /= '"' && c /= '\\'
