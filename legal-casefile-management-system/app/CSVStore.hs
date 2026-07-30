-- CSVStore.hs
-- Handles all CSV persistence logic.
-- To demonstrate correct and idiomatic use of the cassava library.

module CSVStore where

import qualified Data.ByteString.Lazy as BL
import Data.Csv
import System.Directory
import Types
import qualified Data.Vector as V
import qualified Data.ByteString.Lazy.Char8 as BL8

csvFile :: FilePath
csvFile = "allcases.csv"

-- Ensures the CSV file exists before any operation.
ensureCSV :: IO ()
ensureCSV = do
  exists <- doesFileExist csvFile
  if exists
     then return ()
     else BL.writeFile csvFile $
            encodeDefaultOrderedByName ([] :: [Casefile])

-- Loads all casefiles from CSV into memory.
loadCases :: IO [Casefile]
loadCases = do
  csvData <- BL.readFile csvFile
  -- force the entire file to be read immediately
  BL8.length csvData `seq`
    case decodeByName csvData of
      Left _       -> return []
      Right (_, v) -> return (V.toList v)

-- Writes the full casefile list back to CSV.
saveCases :: [Casefile] -> IO ()
saveCases cases =
  BL.writeFile csvFile $
    encodeDefaultOrderedByName cases
