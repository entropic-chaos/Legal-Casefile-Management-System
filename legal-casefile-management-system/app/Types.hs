{-# LANGUAGE DeriveGeneric #-}

-- Types.hs
-- Defines the core domain data type used throughout the system.
-- Shows data types and typeclass derivation.

module Types where

import GHC.Generics (Generic)
import Data.Csv (FromNamedRecord, ToNamedRecord, DefaultOrdered)

-- Casefile represents a single legal case entry.
-- Strong typing ensures invalid states cannot be represented.
data Casefile = Casefile
  { caseRef        :: String
  , customerName   :: String
  , icNo           :: String
  , address        :: String
  , purchasePrice  :: Double
  , titleNo        :: String
  , lotNo          :: String
  , builtUpArea    :: Double
  , landArea       :: Double
  , loanAmount     :: Double
  , loanTenure     :: Int
  , interestRate   :: Double
  } deriving (Show, Generic)

-- Cassava typeclass instances enable header-based CSV encoding/decoding.
instance FromNamedRecord Casefile
instance ToNamedRecord Casefile
instance DefaultOrdered Casefile
