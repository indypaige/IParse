module Text.IParse.Char where

import Text.IParse.Iterator
import Text.IParse.Internal
import Control.Applicative
import Text.IParse.Stream

char :: (Iter f a, Item a ~ Char) => Char -> IParse k e e' (f a) (Item a)
char c = satisfy (== c)

alpha :: (Iter f a, Item a ~ Char) => IParse k e e' (f a) (Item a)
alpha = range 'a' 'z' <|> range 'A' 'Z'

digit :: (Iter f a, Item a ~ Char) => IParse k e e' (f a) (Item a)
digit = range '0' '9'

alnum :: (Iter f a, Item a ~ Char) => IParse k e e' (f a) (Item a)
alnum = alpha <|> digit
