-- UI.hs
-- Handles console output and formatting logic.

module UI where

import Data.List (intercalate)
import Numeric (showFFloat)
import System.IO (hFlush, stdout)

-- Splits a list into chunks of a given size.
chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs =
  let (first, rest) = splitAt n xs
  in first : chunksOf n rest

-- Prints the main menu.
printMainMenu :: IO ()
printMainMenu = do
  putStrLn "1. Add new casefile"
  putStrLn "2. Update casefile"
  putStrLn "3. Delete casefile"
  putStrLn "4. View summary of casefiles"
  putStrLn "5. Generate report"
  putStrLn "6. Legal Calculator App"
  putStrLn "7. Exit system"
  putStrLn ""
  putStr "Please enter the number of the option you wish to select: "
  hFlush stdout

-- Displays 'Purchase Price' and 'Loan Amount' fields as currency (comma-separated, 2 decimals).
formatRM :: Double -> String
formatRM x =
  let s = showFFloat (Just 2) x ""
      (a,b) = span (/='.') s
  in reverse (intercalate "," (chunksOf 3 (reverse a))) ++ b
