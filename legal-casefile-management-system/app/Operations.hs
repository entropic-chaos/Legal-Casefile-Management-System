-- Operations.hs
-- Implements all function logic for the Casefile Management System.
-- Sections are organised by use cases and helpers to improve readability, maintainability, and reusability.

module Operations where

import Types
import CSVStore
import Validation
import Text.Read (readMaybe)
import Data.Char (toLower)
import Text.Printf (printf)

-- =====================================================
-- CREATE OPERATION
-- =====================================================

-- Add a new casefile to the CSV store.
-- Prompts the user for all required fields and confirms correctness
-- before saving.
addCasefile :: IO ()
addCasefile = do
  putStrLn "\nPlease enter the data for the new casefile below."
  result <- promptCasefile
  case result of
    Nothing ->
      putStrLn "\nOperation cancelled. No changes were made."
    Just casefile -> do
      cases <- loadCases
      saveCases (cases ++ [casefile])
      putStrLn "\nNew casefile successfully added."

-- Prompt for a full casefile and request confirmation.
-- Returns Nothing if the user cancels.
promptCasefile :: IO (Maybe Casefile)
promptCasefile = do
  cf <- collectCasefile
  choice <- promptYesNoCancel
    "\nPlease check that the data entered above is correct. Enter ‘y’ for yes, ‘n’ for no or 'c' to cancel: "
  case choice of
    'y' -> return (Just cf)
    'n' -> promptCasefile
    'c' -> return Nothing
    _   -> return Nothing

-- Collect all casefile fields with validation.
collectCasefile :: IO Casefile
collectCasefile = do
  ref   <- promptUniqueCaseRef
  name  <- promptValidated "Customer Name: " isName
  ic    <- promptValidated "IC No.: "
            (\s -> length s <= 12 && isNumericOnly s)
  addr  <- promptValidated "Address: "
            (\s -> not (null s) && head s /= ' ')
  price <- readDouble "Purchase Price (RM): "
  title <- promptValidated "Title No.: " isAlnumOnly
  lot   <- promptValidated "Lot No.: " isAlnumOnly
  bua   <- readDouble "Built-Up Area (sqft): "
  la    <- readDouble "Land Area (sqft): "
  loan  <- readDouble "Loan Amount (RM): "
  ten   <- readInt    "Loan Tenure (months): "
  rate  <- readDouble "Interest Rate (%): "

  return Casefile
    { caseRef       = ref
    , customerName  = name
    , icNo          = ic
    , address       = addr
    , purchasePrice = price
    , titleNo       = title
    , lotNo         = lot
    , builtUpArea   = bua
    , landArea      = la
    , loanAmount    = loan
    , loanTenure    = ten
    , interestRate  = rate
    }

-- =====================================================
-- UPDATE OPERATION
-- =====================================================

-- Update an existing casefile identified by reference.
updateCasefile :: IO ()
updateCasefile = do
  cases <- loadCases
  if null cases
    then putStrLn "No casefiles found."
    else do
      (target, remaining) <- promptCasefileWithRest cases
      mUpdated <- updateFields target
      case mUpdated of
        Nothing ->
          putStrLn "\nOperation cancelled. No changes were made."
        Just updated -> do
          saveCases (updated : remaining)
          putStrLn "\nCasefile successfully updated."

-- Prompt user to select and update a specific field.
updateFields :: Casefile -> IO (Maybe Casefile)
updateFields cf = do
  putStrLn "\nThe following casefile was found:\n"
  printNumberedCasefile cf

  choice <- promptValidated
    "\nSelect the field number to update or enter ‘c’ to cancel: "
    (\s -> map toLower s == "c" || isNumericOnly s)

  case map toLower choice of
    "c" -> return Nothing
    _   -> updateField cf (read choice)

-- Update a single field and request confirmation.
updateField :: Casefile -> Int -> IO (Maybe Casefile)
updateField cf n = do
  updated <- case n of
    2  -> updateText   "Customer Name" isName        (\v -> cf { customerName = v })
    3  -> updateText   "IC No."         isNumericOnly (\v -> cf { icNo = v })
    4  -> updateText   "Address"        (not . null) (\v -> cf { address = v })
    5  -> updateDouble "Purchase Price"              (\v -> cf { purchasePrice = v })
    6  -> updateText   "Title No."      isAlnumOnly  (\v -> cf { titleNo = v })
    7  -> updateText   "Lot No."        isAlnumOnly  (\v -> cf { lotNo = v })
    8  -> updateDouble "Built-Up Area"               (\v -> cf { builtUpArea = v })
    9  -> updateDouble "Land Area"                   (\v -> cf { landArea = v })
    10 -> updateDouble "Loan Amount"                 (\v -> cf { loanAmount = v })
    11 -> updateInt    "Loan Tenure"                 (\v -> cf { loanTenure = v })
    12 -> updateDouble "Interest Rate"               (\v -> cf { interestRate = v })
    _  -> return cf

  confirm <- promptValidated
    "\nPlease check that the updated data is correct. Enter ‘y’ for yes, ‘n’ for no and ‘c’ for cancel: "
    (\s -> map toLower s `elem` ["y", "n", "c"])

  case map toLower confirm of
    "y" -> return (Just updated)
    "n" -> updateField cf n
    "c" -> return Nothing
    _   -> return Nothing

-- Display casefile fields with index numbers.
printNumberedCasefile :: Casefile -> IO ()
printNumberedCasefile cf = do
  putStrLn $ "1. Casefile Reference: " ++ caseRef cf
  putStrLn $ "2. Customer Name: " ++ customerName cf
  putStrLn $ "3. IC No.: " ++ icNo cf
  putStrLn $ "4. Address: " ++ address cf
  putStrLn $ "5. Purchase Price: " ++ show (purchasePrice cf)
  putStrLn $ "6. Title No.: " ++ titleNo cf
  putStrLn $ "7. Lot No.: " ++ lotNo cf
  putStrLn $ "8. Built-Up Area: " ++ show (builtUpArea cf)
  putStrLn $ "9. Land Area: " ++ show (landArea cf)
  putStrLn $ "10. Loan Amount: " ++ show (loanAmount cf)
  putStrLn $ "11. Loan Tenure: " ++ show (loanTenure cf)
  putStrLn $ "12. Interest Rate: " ++ show (interestRate cf)

-- =====================================================
-- DELETE OPERATION
-- =====================================================

-- Delete a casefile after confirmation.
deleteCasefile :: IO ()
deleteCasefile = do
  cases <- loadCases
  if null cases
    then putStrLn "No casefiles found."
    else do
      (target, remaining) <- promptCasefileWithRest cases
      confirmed <- confirmDelete target
      if confirmed
        then saveCases remaining >> putStrLn "\nCasefile successfully deleted."
        else putStrLn "\nOperation cancelled. No changes were made."

-- Confirm deletion in two stages.
confirmDelete :: Casefile -> IO Bool
confirmDelete cf = do
  putStrLn "\nThe following casefile will be deleted:\n"
  printNumberedCasefile cf

  choice <- promptValidated
    "\nEnter ‘d’ to delete or ‘c’ to cancel: "
    (\s -> map toLower s `elem` ["d", "c"])

  case map toLower choice of
    "c" -> return False
    "d" -> finalDeleteConfirm
    _   -> return False

finalDeleteConfirm :: IO Bool
finalDeleteConfirm = do
  response <- promptValidated
    "WARNING! Deleting a casefile cannot be undone and all data in the deleted casefile will be permanently irretrievable. Type ‘yes’ to confirm deletion or ‘c’ to cancel: "
    (\s -> map toLower s == "yes" || map toLower s == "c")

  return (map toLower response == "yes")

-- =====================================================
-- VIEW OPERATION
-- =====================================================

-- Display a one-line summary of all casefiles.
viewCasefileSummary :: IO ()
viewCasefileSummary = do
  putStrLn ""
  cases <- loadCases
  if null cases
    then putStrLn "No casefiles available."
    else do
      printSummaryHeader
      mapM_ printSummaryRow cases

printSummaryHeader :: IO ()
printSummaryHeader = do
  printf "%-12s %-20s %-14s %-15s %-10s %-10s %-15s\n"
    "Reference" "Customer Name" "IC No."
    "Purchase (RM)" "Title No." "Lot No." "Loan (RM)"
  putStrLn (replicate 100 '-')

printSummaryRow :: Casefile -> IO ()
printSummaryRow cf =
  printf "%-12s %-20s %-14s %-15.2f %-10s %-10s %-15.2f\n"
    (caseRef cf)
    (customerName cf)
    (icNo cf)
    (purchasePrice cf)
    (titleNo cf)
    (lotNo cf)
    (loanAmount cf)

-- =====================================================
-- REPORT OPERATION
-- =====================================================

-- Generate a full text report for a selected casefile.
generateReport :: IO ()
generateReport = do
  cases <- loadCases
  if null cases
    then putStrLn "No casefiles available."
    else do
      cf <- promptCasefileByRef cases

      choice <- promptValidated
        "\nEnter ‘g’ to generate the report or ‘c’ to cancel: "
        (\s -> map toLower s `elem` ["g", "c"])

      case map toLower choice of
        "c" ->
          putStrLn "\nOperation cancelled. No changes were made."
        "g" -> do
          writeReportFile cf
          putStrLn "\nReport successfully generated."
        _ ->
          putStrLn "Operation cancelled. No changes were made."

writeReportFile :: Casefile -> IO ()
writeReportFile cf = do
  let filename = caseRef cf ++ "-Full_Casefile_Report.txt"
      content  = unlines
        [ "Full Casefile Report"
        , "===================="
        , ""
        , "Casefile Reference: " ++ caseRef cf
        , "Customer Name: " ++ customerName cf
        , "IC No.: " ++ icNo cf
        , "Address: " ++ address cf
        , "Purchase Price (RM): " ++ show (purchasePrice cf)
        , "Title No.: " ++ titleNo cf
        , "Lot No.: " ++ lotNo cf
        , "Built-Up Area (sqft): " ++ show (builtUpArea cf)
        , "Land Area (sqft): " ++ show (landArea cf)
        , "Loan Amount (RM): " ++ show (loanAmount cf)
        , "Loan Tenure (months): " ++ show (loanTenure cf)
        , "Interest Rate (%): " ++ show (interestRate cf)
        ]
  writeFile filename content

-- =====================================================
-- CALCULATE OPERATION
-- =====================================================

legalCalculator :: IO ()
legalCalculator = do
  purchase <- readDouble "Purchase Price (RM): "
  loan     <- readDouble "Loan Amount (RM): "

  let legalFee   = calcLegalFee purchase
      transferSD = calcTransferStampDuty purchase
      loanSD     = loan * 0.005

  printf "\nEstimated Legal Fee: RM %.2f\n" legalFee
  printf "Estimated Transfer Stamp Duty: RM %.2f\n" transferSD
  printf "Estimated Loan Stamp Duty: RM %.2f\n" loanSD

calcLegalFee :: Double -> Double
calcLegalFee price
  | price <= 500000 = price * 0.0125
  | otherwise      =
      500000 * 0.0125 +
      min (price - 500000) 7000000 * 0.01

calcTransferStampDuty :: Double -> Double
calcTransferStampDuty price =
  tier price 100000 0.01 +
  tier (price - 100000) 400000 0.02 +
  tier (price - 500000) 500000 0.03 +
  max 0 (price - 1000000) * 0.04
  where
    tier p limit rate
      | p <= 0    = 0
      | otherwise = min p limit * rate

-- =====================================================
-- SHARED LOOKUP HELPERS
-- =====================================================

-- Re-prompts user if a casefile reference already exists in the CSV.
promptUniqueCaseRef :: IO String
promptUniqueCaseRef = do
  cases <- loadCases
  ref <- promptValidated
           "\nCasefile Reference: "
           (\s -> length s <= 8 && isAlnumOnly s)

  if any (\c -> caseRef c == ref) cases
    then do
      putStrLn "This casefile reference already exists. Please enter a unique reference."
      promptUniqueCaseRef
    else
      return ref

-- Prompt for a reference and return the matching casefile.
promptCasefileByRef :: [Casefile] -> IO Casefile
promptCasefileByRef cases = do
  ref <- promptValidated
           "\nPlease enter the reference of the casefile: "
           isAlnumOnly
  case filter (\c -> caseRef c == ref) cases of
    [] -> do
      putStrLn "File reference not found. Please try again."
      promptCasefileByRef cases
    (cf:_) -> return cf

-- Prompt for a reference and return the casefile plus remaining list.
promptCasefileWithRest :: [Casefile] -> IO (Casefile, [Casefile])
promptCasefileWithRest cases = do
  ref <- promptValidated
           "\nPlease enter the reference of the casefile: "
           isAlnumOnly
  case break (\c -> caseRef c == ref) cases of
    (_, []) -> do
      putStrLn "File reference not found. Please try again."
      promptCasefileWithRest cases
    (before, target:after) ->
      return (target, before ++ after)

-- =====================================================
-- INPUT HELPERS
-- =====================================================

readDouble :: String -> IO Double
readDouble msg = do
  s <- promptValidated msg isDecimal
  case readMaybe s of
    Just n  -> return n
    Nothing -> readDouble msg

readInt :: String -> IO Int
readInt msg = do
  s <- promptValidated msg isNumericOnly
  case readMaybe s of
    Just n  -> return n
    Nothing -> readInt msg

isDecimal :: String -> Bool
isDecimal s =
  case readMaybe s :: Maybe Double of
    Just n  -> n >= 0
    Nothing -> False

updateText :: String -> (String -> Bool) -> (String -> Casefile) -> IO Casefile
updateText label validator apply = do
  val <- promptValidated (label ++ ": ") validator
  return (apply val)

updateDouble :: String -> (Double -> Casefile) -> IO Casefile
updateDouble label apply = do
  val <- readDouble (label ++ ": ")
  return (apply val)

updateInt :: String -> (Int -> Casefile) -> IO Casefile
updateInt label apply = do
  val <- readInt (label ++ ": ")
  return (apply val)
