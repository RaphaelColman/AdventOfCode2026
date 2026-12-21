{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

module Web.AoCUtils (
  getPuzzleInput,
  getTestPuzzleInput,
  ConfigError (MkGenericConfigError),
) where

import Advent (
  AoC (AoCInput),
  AoCError,
  AoCOpts (AoCOpts),
  mkDay_,
  runAoC,
 )
import Common.FileUtils (getTestInputFile)
import Control.Monad.Trans.Except (
  ExceptT (ExceptT),
  withExceptT,
 )
import qualified Data.Text as T
import Data.Yaml (FromJSON, decodeFileEither)
import Data.Yaml.Aeson (ParseException)
import GHC.Generics
import System.Directory (getCurrentDirectory)
import Advent.API (AoCUserAgent(AoCUserAgent))

data ConfigError
  = MkAoCError AoCError
  | MkGenericConfigError String
  | MkParseError ParseException
  deriving (Show)

data Env = Env
  { aocYear :: !Integer
  , sessionKey :: !String
  }
  deriving (Generic)

instance FromJSON Env

getPuzzleInput :: Integer -> ExceptT ConfigError IO String
getPuzzleInput day = do
  env <- readEnv
  let opts = mkOpts env.sessionKey (show env.aocYear)
  input <- getPuzzleInput' day opts
  pure $ T.unpack input

getTestPuzzleInput :: Integer -> ExceptT ConfigError IO String
getTestPuzzleInput day = do
  env <- readEnv
  ExceptT $ do
    input <- getTestInputFile (show env.aocYear) (fromInteger day)
    pure $ Right input

mkOpts :: String -> String -> AoCOpts
mkOpts sessionKey year = AoCOpts sessionKey (read year :: Integer) ua (Just "res") False 3000000 False
  where
    ua = AoCUserAgent "" ""
    --There is a defaultAocOps I can use for this

getPuzzleInput' :: Integer -> AoCOpts -> ExceptT ConfigError IO T.Text
getPuzzleInput' day opts = withExceptT MkAoCError $ ExceptT $ runAoC opts $ AoCInput $ mkDay_ day

readEnv :: ExceptT ConfigError IO Env
readEnv = withExceptT MkParseError $ ExceptT $ do
  workingDirectory <- getCurrentDirectory
  decodeFileEither $ workingDirectory ++ "/.env.yaml"

