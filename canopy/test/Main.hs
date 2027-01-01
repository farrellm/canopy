module Main (main) where

import Test.Canopy qualified
import Test.Canopy.App.Host qualified
import Test.Canopy.App.Interpret qualified
import Test.Canopy.App.Run qualified
import Test.Canopy.App.Screen qualified
import Test.Canopy.App.Session qualified
import Test.Canopy.App.Update qualified
import Test.Canopy.Child qualified
import Test.Canopy.Child.Paste qualified
import Test.Canopy.Child.Pty qualified
import Test.Canopy.Optics qualified
import Test.Canopy.Profile qualified
import Test.Canopy.Profile.Repls qualified
import Test.Canopy.Session.Echo qualified
import Test.Canopy.Session.Frame qualified
import Test.Canopy.Session.Submit qualified
import Test.Canopy.Units qualified
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main =
  defaultMain $
    testGroup
      "canopy"
      [ Test.Canopy.tests,
        Test.Canopy.App.Update.tests,
        Test.Canopy.App.Host.tests,
        Test.Canopy.App.Interpret.tests,
        Test.Canopy.App.Run.tests,
        Test.Canopy.App.Screen.tests,
        Test.Canopy.App.Session.tests,
        Test.Canopy.Child.tests,
        Test.Canopy.Child.Paste.tests,
        Test.Canopy.Child.Pty.tests,
        Test.Canopy.Optics.tests,
        Test.Canopy.Profile.tests,
        Test.Canopy.Profile.Repls.tests,
        Test.Canopy.Session.Echo.tests,
        Test.Canopy.Session.Frame.tests,
        Test.Canopy.Session.Submit.tests,
        Test.Canopy.Units.tests
      ]
