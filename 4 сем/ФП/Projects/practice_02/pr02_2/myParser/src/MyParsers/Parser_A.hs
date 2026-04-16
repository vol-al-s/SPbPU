module MyParsers.Parser_A where

import Data.Attoparsec.Text
import MyTypes.MyMaybe
import Control.Applicative (Alternative(..))
import Data.Char (digitToInt)
import Data.Text (pack, unpack)

digitA :: Parser Int
digitA = digitToInt <$> digit

multiplicationA :: Parser Int
multiplicationA = (*) <$> digitA <* char '*' <*> digitA

digitsA :: Parser Int
digitsA = Prelude.foldl (\x y -> x * 10 + y) 0 <$> some digitA

finalMultA :: Parser Int
finalMultA = (*) <$> digitsA <* char '*' <*> digitsA

finalPlusA :: Parser Int
finalPlusA = (+) <$> digitsA <* char '+' <*> digitsA

plusOrMultAttoparsec :: Parser Int
plusOrMultAttoparsec = finalMultA <|> finalPlusA

runParser :: Parser Int -> String -> MyMaybe (String, Int)
runParser p input =
    case parseOnly ((,) <$> p <*> takeText) (pack input) of
        Left _       -> MyNothing
        Right (x, r) -> MyJust (unpack r, x)

{-
Примеры вызовов из ghci

digitA
parseOnly digitA (pack "1ABC")
-- Right 1

parseOnly digitA (pack "ABC")
-- Left "Failed reading: satisfy"


multiplicationA
parseOnly multiplicationA (pack "2*3")
-- Right 6

parseOnly multiplicationA (pack "g*3")
-- Left "Failed reading: satisfy"


digitsA
parseOnly digitsA (pack "123ABC")
-- Right 123

parseOnly digitsA (pack "ABC")
-- Left "Failed reading: satisfy"


finalMultA
parseOnly ((,) <$> finalMultA <*> takeText) (pack "12*345dsf")
-- Right (4140,"dsf")

parseOnly ((,) <$> finalMultA <*> takeText) (pack "12+345dsf")
-- Left "string"


finalPlusA
parseOnly ((,) <$> finalPlusA <*> takeText) (pack "12+345dsf")
-- Right (357,"dsf")

parseOnly ((,) <$> finalPlusA <*> takeText) (pack "12*345dsf")
-- Left "string"


plusOrMultAttoparsec
parseOnly ((,) <$> plusOrMultAttoparsec <*> takeText) (pack "12*345dsf")
-- Right (4140,"dsf")

parseOnly ((,) <$> plusOrMultAttoparsec <*> takeText) (pack "12+345dsf")
-- Right (357,"dsf")


runParser
runParser plusOrMultAttoparsec "12*345dsf"
-- MyJust ("dsf",4140)

runParser plusOrMultAttoparsec "12+345dsf"
-- MyJust ("dsf",357)

runParser plusOrMultAttoparsec "ab+345"
-- MyNothing
-}