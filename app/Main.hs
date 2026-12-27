module Main (main) where

import Data.Effectful.CodeReview.Types (ReviewMode (..))
import Data.Effectful.ReviewEvaluation qualified as Evaluation
import GHC.IO.Encoding (setFileSystemEncoding, setForeignEncoding, setLocaleEncoding, utf8)
import Relude
import Start (startApp)
import System.IO (hSetEncoding)


main :: IO ()
main = do
  -- The image sets no locale, so text written to stdout/stderr was ASCII-encoded and an em dash threw
  -- "hPutChar: invalid argument" (2026-12-27).
  traverse_ ($ utf8) [setLocaleEncoding, setFileSystemEncoding, setForeignEncoding]
  traverse_ (`hSetEncoding` utf8) [stdout, stderr]
  getArgs >>= \case
    [] -> startApp
    ["evaluate-impact", input, output] -> Evaluation.mainEvaluation (BoundedPatch :| [CheckoutHarness]) input output
    ["evaluate-impact", "bounded-patch", input, output] -> Evaluation.mainEvaluation (BoundedPatch :| []) input output
    ["evaluate-impact", "checkout-harness", input, output] -> Evaluation.mainEvaluation (CheckoutHarness :| []) input output
    ["evaluate-source", input, output] -> Evaluation.mainSourceEvaluation (BoundedPatch :| [CheckoutHarness]) input output
    ["evaluate-source", "bounded-patch", input, output] -> Evaluation.mainSourceEvaluation (BoundedPatch :| []) input output
    ["evaluate-source", "checkout-harness", input, output] -> Evaluation.mainSourceEvaluation (CheckoutHarness :| []) input output
    _ -> die "Usage: monoscope-server [{evaluate-impact|evaluate-source} [bounded-patch|checkout-harness] CASE.json RESULT.json]"
