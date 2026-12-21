{-# LANGUAGE OverloadedStrings #-}

module Common.FileUtils where

import Data.Text (unpack)
import Data.Text.Lazy (toStrict)
import System.Directory
import System.IO
import Text.Format ((~%), (~~))

readFileToString :: String -> IO String
readFileToString filePath = do
  handle <- openFile filePath ReadMode
  hGetContents handle

getTestInputFile :: String -> Int -> IO String
getTestInputFile year puzzleNumber = do
  workingDirectory <- getCurrentDirectory
  let path = "{workingDirectory}/res/test_inputs/{year}/{puzzleNumber}.txt" ~~ ("workingDirectory" ~% workingDirectory) ~~ ("year" ~% year) ~~ ("puzzleNumber" ~% show puzzleNumber)
  readFileToString $ unpack $ toStrict path
