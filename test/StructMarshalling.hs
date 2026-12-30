-- | Runs the checks of the struct-marshalling test suite.
--
-- Headless: needs SDL, not a display. A check that throws counts as failed. Exits with a
-- non-zero status if a check fails.
module Main (main) where

import Control.Exception (SomeException, displayException, try)
import Control.Monad (forM)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import StructMarshallingChecks (Check (..), Outcome (..), checks)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  outcomes <- forM checks $ \(Check name run) -> do
    -- A check that throws has failed; the ones after it still have something to say.
    outcome <- either (Fail . displayException) id <$> (try run :: IO (Either SomeException Outcome))
    putStrLn $ case outcome of
      Pass -> "  ok    " ++ name
      Skip why -> "  SKIP  " ++ name ++ ": " ++ why
      Fail why -> "  FAIL  " ++ name ++ ": " ++ why
    return outcome
  let failed = length [() | Fail _ <- outcomes]
  putStrLn (show (length outcomes - failed) ++ " of " ++ show (length outcomes) ++ " checks passed")
  if failed == 0 then exitSuccess else exitFailure
