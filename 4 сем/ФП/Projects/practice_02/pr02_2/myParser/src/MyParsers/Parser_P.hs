module MyParsers.Parser_P where

import Text.Parsec.Prim
import Text.Parsec.Combinator()
import Text.Parsec.String (Parser)
import Text.Parsec
import MyTypes.MyMaybe
import Control.Applicative ( Alternative(..)) 
import Data.Char



digitP :: Parser Int
digitP = digitToInt <$> digit

multiplicationP :: Parser Int 
multiplicationP = (*) <$> digitP <* char '*' <*> digitP 

digitsP :: Parser Int
digitsP = foldl (\x y -> x * 10 + y) 0 <$> some digitP


finalMultP :: Parser Int
finalMultP = (*) <$> digitsP <* char '*' <*> digitsP

finalPlusP :: Parser Int
finalPlusP = (+) <$> digitsP <* char '+' <*> digitsP

plusOrMultParsec :: Parser Int
plusOrMultParsec = try finalMultP Text.Parsec.<|> finalPlusP

runParser :: Parser Int -> String -> MyMaybe (String, Int)
runParser p input = case parse ((,) <$> p <*> Text.Parsec.many anyChar) "" input of
    Left _ -> MyNothing
    Right (px,aC) -> MyJust (aC,px)

{-
try :: ParsecT s u m a -> ParsecT s u m a 
The parser try p behaves like parser p, except that it pretends that it hasn't consumed any input when an error occurs.

This combinator is used whenever arbitrary look ahead is needed. Since it pretends that it hasn't consumed any input when p 
fails, the (<|>) combinator will try its second alternative even when the first parser failed while consuming input.-}

{-char :: Char -> Parser Char Char
char c  = satisfy (== c)
-- runParser (char 'a') "asd"

lower :: Parser Char Char
lower = satisfy isLower

digit :: Parser Char Int
digit = digitToInt <$> satisfy isDigit

multiplication :: Parser Char Int 
multiplication = (*) <$> digit <* char '*' <*> digit 
--Применить умножить к числу digit (digit * ) /игнор * / digit -> (digit * /*/ digit)

lowers :: Parser Char String
lowers = (:) <$> lower <*> lowers <|> pure ""

digits :: Parser Char Int
digits = foldl (\x y -> x * 10 + y) 0 <$> some digit
--применяем ко всем цифрам в строке функцию

finalMult :: Parser Char Int
finalMult = (*) <$> digits <* char '*' <*> digits

finalPlus :: Parser Char Int
finalPlus = (+) <$> digits <* char '+' <*> digits

plusOrMult :: Parser Char Int
plusOrMult = finalMult <|> finalPlus-}