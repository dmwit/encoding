import Control.Monad
import System.Exit
import Test.HUnit
import Test.Tests

hunitTests =
    [ ("utf8Tests", utf8Tests)
    , ("utf16Tests", utf16Tests)
    , ("punycodeTests", punycodeTests)
    , ("isoTests", isoTests)
    , ("jisTests", jisTests)
    , ("gb18030Tests", gb18030Tests)
    ]

main = do
    identitiesPassed <- identityTests
    counts <- forM hunitTests $ \(name, test) -> do
        putStrLn $ "running " ++ name
        c <- runTestTT test
        print c
        return c
    let hunitPassed = all (\c -> errors c == 0 && failures c == 0) counts
    unless (identitiesPassed && hunitPassed) exitFailure
