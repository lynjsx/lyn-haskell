-- | What is written in JavaScript by hand (rt/head.js), under these names after H.J$. The bodies here never run.
module LynRt.Js where
import Data.Text (Text)

no :: a
no = no

addInt, subInt, mulInt, quotInt, remInt, divInt, modInt :: Int -> Int -> Int
addInt = no; subInt = no; mulInt = no; quotInt = no; remInt = no; divInt = no; modInt = no
addInteger, subInteger, mulInteger, quotInteger, remInteger, divInteger, modInteger :: Integer -> Integer -> Integer
addInteger = no; subInteger = no; mulInteger = no; quotInteger = no; remInteger = no; divInteger = no; modInteger = no
addD, subD, mulD, divD, powD, atan2D :: Double -> Double -> Double
addD = no; subD = no; mulD = no; divD = no; powD = no; atan2D = no
same, less, lessEq :: a -> a -> Bool
same = no; less = no; lessEq = no
sameText, lessText :: Text -> Text -> Bool
sameText = no; lessText = no
toInt :: Integer -> Int
toInt = no
fromInt :: Int -> Integer
fromInt = no
intD :: Integer -> Double
intD = no
truncD :: Double -> Integer
truncD = no
numerD, denomD :: Double -> Integer
numerD = no; denomD = no
ratioD :: Integer -> Integer -> Double
ratioD = no
mathD :: Text -> Double -> Double
mathD = no
isNaND, isInfD, isNegZeroD :: Double -> Bool
isNaND = no; isInfD = no; isNegZeroD = no
showInt :: Integer -> String
showInt = no
showD :: Double -> String
showD = no
packJ :: String -> Text
packJ = no
unpackJ :: Text -> String
unpackJ = no
appendT :: Text -> Text -> Text
appendT = no
lengthT :: Text -> Int
lengthT = no
concatT :: [Text] -> Text
concatT = no
joinT :: Text -> [Text] -> Text
joinT = no
replaceT :: Text -> Text -> Text -> Text
replaceT = no
splitT :: Text -> Text -> [Text]
splitT = no
hasT, startsT, endsT :: Text -> Text -> Bool
hasT = no; startsT = no; endsT = no
upperT, lowerT :: Text -> Text
upperT = no; lowerT = no
upperC, lowerC :: Char -> Char
upperC = no; lowerC = no
classC :: Text -> Char -> Bool
classC = no
ordC :: Char -> Int
ordC = no
chrC :: Int -> Char
chrC = no
failJ :: String -> a
failJ = no
pureIO :: a -> IO a
pureIO = no
bindIO :: IO a -> (a -> IO b) -> IO b
bindIO = no
bits :: Text -> Int -> Int -> Int
bits = no
