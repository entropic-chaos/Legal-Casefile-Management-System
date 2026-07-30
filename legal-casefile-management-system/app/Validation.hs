-- Validation.hs
-- Centralised input validation logic.
-- To demonstrate polymorphism and higher-order functions.

module Validation where

import Data.Char
import System.IO (hFlush, stdout)

-- Generic validated prompt.
-- Polymorphic predicate allows reuse for all fields.
promptValidated :: String -> (String -> Bool) -> IO String
promptValidated message validator = do
  putStr message
  hFlush stdout
  input <- getLine
  if null input || not (validator input)
     then do
       putStrLn "\nInvalid input detected. Please enter valid characters only:"
       promptValidated message validator
     else return input

-- Prompt for yes / no / cancel input.
promptYesNoCancel :: String -> IO Char
promptYesNoCancel message = do
  putStr message
  hFlush stdout
  input <- getLine
  case map toLower input of
    "y" -> return 'y'
    "n" -> return 'n'
    "c" -> return 'c'
    _   -> do
      putStrLn "Invalid input. Please only enter ‘y’ for yes, ‘n’ for no and ‘c’ for cancel: "
      promptYesNoCancel message

-- Cancellation handler shared across the system.
cancel :: IO Char
cancel = do
  putStrLn "Operation cancelled. Returning to main menu."
  return 'c'

-- Common validators
isAlphaOnly, isAlnumOnly, isNumericOnly :: String -> Bool
isAlphaOnly   = all isAlpha
isAlnumOnly   = all isAlphaNum
isNumericOnly = all isDigit

-- Special validator for customer name field - allows spaces but cannot be empty and cannot start with space.
isName :: String -> Bool
isName s =
  not (null s)
  && head s /= ' '
  && all (\c -> isAlpha c || c == ' ') s