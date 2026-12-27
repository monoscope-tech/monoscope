module Pages.MonitorsSpec (spec) where

import Data.Text qualified as T
import Lucid (renderText)
import Pages.Monitors (ScheduleCondition (..), monitorScheduleSection_)
import Relude
import Test.Hspec


spec :: Spec
spec = describe "monitorScheduleSection_" do
  -- monitorEditor_keepsAScheduleOutsideThePresets (2026-12-12): a monitor saved with a 180-minute window
  -- (via the API) had no matching option, the browser fell back to "the last minute", and re-saving the
  -- editor silently shrank two production monitors to a 1-minute window.
  it "monitorEditor_keepsAScheduleOutsideThePresets" do
    let html = toStrict $ renderText $ monitorScheduleSection_ "Startup" 45 180 FixedThreshold
    (T.isInfixOf "value=\"180m\" selected" html, T.isInfixOf "value=\"45m\" selected" html) `shouldBe` (True, True)
