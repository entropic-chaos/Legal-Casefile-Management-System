-- Main.hs
-- Program entry point and menu dispatcher.

module Main where

import CSVStore
import UI
import Operations

main :: IO ()
main = do
  ensureCSV
  putStrLn "\nWelcome to the Casefile Management System!\n"
  menuLoop

menuLoop :: IO ()
menuLoop = do
  printMainMenu
  choice <- getLine
  case choice of
    "1" -> do
      _ <- addCasefile
      pause >> menuLoop

    "2" -> do
      updateCasefile
      pause >> menuLoop

    "3" -> do
      deleteCasefile
      pause >> menuLoop

    "4" -> do
      viewCasefileSummary
      pause >> menuLoop

    "5" -> do
      generateReport
      pause >> menuLoop

    "6" -> do
      legalCalculator
      pause >> menuLoop

    "7" ->
      putStrLn "\nThank you for using the Casefile Management System!\n"

    _ -> do
      putStrLn "Invalid selection."
      menuLoop

pause :: IO ()
pause = do
  putStrLn "\nPress Enter to return to the main menu."
  _ <- getLine
  return ()

