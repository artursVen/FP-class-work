-- Programma uzdod jautājumus un nosaka, vai radījums ir zīdītājs.
-- Pazīmes tiek lasītas no faila pazimes.txt.
-- Palaišana: runghc Main.hs

module Main where

import Control.Exception (IOException, try)
import Data.Char (isSpace, toLower)
import Data.List (dropWhileEnd, isPrefixOf)
import System.IO

-- Datu tipi ---------------------------------------------------------

type Pazime = String

data Atbilde = Ja | Ne | Nezinu
  deriving (Show, Eq)

data Rezultats = IrZiditajs | NavZiditajs | NepietiekDatu
  deriving (Show, Eq)

-- Tīrās funkcijas (bez ievades un izvades) --------------------------

-- Noņem atstarpes teksta sākumā un beigās.
trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

-- Pārvērš faila saturu pazīmju sarakstā.
-- Either monāde: Left ir kļūdas paziņojums, Right ir derīgs saraksts.
parseFeatures :: String -> Either String [Pazime]
parseFeatures saturs
  | length pazimes < 5 = Left "Failā jābūt vismaz 5 pazīmēm."
  | otherwise          = Right pazimes
  where
    pazimes = filter isFeature (map trim (lines saturs))
    isFeature rinda = not (null rinda) && not ("#" `isPrefixOf` rinda)

-- Izveido jautājumu no pazīmes.
makeQuestion :: Pazime -> String
makeQuestion pazime = "Vai " ++ pazime ++ "?"

-- Pārvērš lietotāja tekstu atbildē.
-- Maybe monāde: Nothing nozīmē, ka atbilde nav saprasta.
parseAnswer :: String -> Maybe Atbilde
parseAnswer teksts
  | atbilde `elem` ["jā", "ja", "j"]   = Just Ja
  | atbilde `elem` ["nē", "ne", "n"]   = Just Ne
  | atbilde `elem` ["nezinu", "nez"]   = Just Nezinu
  | otherwise                          = Nothing
  where
    atbilde = map toLower (trim teksts)

resultText :: Rezultats -> String
resultText IrZiditajs    = "Tas ir zīdītājs."
resultText NavZiditajs   = "Nav zīdītājs."
resultText NepietiekDatu = "Nepietiek datu."

-- Darbības ar ievadi un izvadi (IO monāde) --------------------------

-- Uzdod jautājumu, līdz saņemta saprotama atbilde.
askQuestion :: String -> IO Atbilde
askQuestion jautajums = do
  putStr (jautajums ++ " (Jā / Nē / Nezinu): ")
  ievade <- getLine
  case parseAnswer ievade of
    Just atbilde -> return atbilde
    Nothing      -> do
      putStrLn "Nesapratu atbildi. Lūdzu, ievadiet: Jā, Nē vai Nezinu."
      askQuestion jautajums

-- Rekursīvi pārbauda pazīmes. Nākamais jautājums seko tikai pēc "Jā".
checkFeatures :: [Pazime] -> IO Rezultats
checkFeatures [] = return IrZiditajs
checkFeatures (pazime : parejas) = do
  atbilde <- askQuestion (makeQuestion pazime)
  case atbilde of
    Ja     -> checkFeatures parejas
    Ne     -> return NavZiditajs
    Nezinu -> return NepietiekDatu

-- Veic pārbaudi. Ja radījums nav atzīts par zīdītāju, piedāvā atkārtot.
runCheck :: [Pazime] -> IO ()
runCheck pazimes = do
  rezultats <- checkFeatures pazimes
  putStrLn ("Rezultāts: " ++ resultText rezultats)
  if rezultats == IrZiditajs
    then putStrLn "Beigas."
    else do
      atkartot <- askQuestion "\nVai atkārtot pārbaudi?"
      if atkartot == Ja
        then runCheck pazimes
        else putStrLn "Beigas."

-- Nolasa failu UTF-8 kodējumā, lai pareizi attēlotu latviešu burtus.
readFileUtf8 :: FilePath -> IO String
readFileUtf8 cels = do
  fails <- openFile cels ReadMode
  hSetEncoding fails utf8
  hGetContents' fails

main :: IO ()
main = do
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  hSetBuffering stdout NoBuffering
  putStrLn "=== Vai radījums ir zīdītājs? ==="
  saturs <- try (readFileUtf8 "pazimes.txt") :: IO (Either IOException String)
  case saturs of
    Left _       -> putStrLn "Kļūda: neizdevās nolasīt failu pazimes.txt."
    Right teksts -> case parseFeatures teksts of
      Left kluda    -> putStrLn ("Kļūda: " ++ kluda)
      Right pazimes -> runCheck pazimes
