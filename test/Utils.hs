module Utils where

import Common.FileUtils (getTestInputFile)
import Text.Trifecta (Parser, foldResult, parseString)
import Text.Trifecta.Result (Result)

parseTestFile :: Int -> Parser a -> IO a
parseTestFile day parser = do
  fileContents <- getTestInputFile "2026" day
  let result = parseString parser mempty fileContents
  pure $ foldResult (\errInfo -> error "Failed to parse") id result
