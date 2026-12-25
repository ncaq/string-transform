{-# LANGUAGE CPP                 #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Main (main) where

import           Data.String.Transform
import qualified Data.Text             as T
import           Test.Tasty
import           Test.Tasty.HUnit
import           Test.Tasty.SmallCheck

main :: IO ()
main = defaultMain $ testGroup "all-tests" tests

tests :: [TestTree]
tests
  = [ testGroup "SmallCheck" smallCheckTest
    , testGroup "Unit tests" hunitTest
    ]

smallCheckTest :: [TestTree]
smallCheckTest
  = [ testProperty "s == toString (toByteStringStrict s)"
      (\(s :: String) -> s == toString (toByteStringStrict s))
    , testProperty "s == toString (toByteStringLazy s)"
      (\(s :: String) -> s == toString (toByteStringLazy s))
    , testProperty "s == toString (toShortByteString s)"
      (\(s :: String) -> s == toString (toShortByteString s))
    , testProperty "s == toString (toTextStrict s)"
      (\(s :: String) -> s == toString (toTextStrict s))
    , testProperty "s == toString (toTextLazy s)"
      (\(s :: String) -> s == toString (toTextLazy s))
#ifdef USE_TEXT_SHORT
    , testProperty "s == toString (toTextShort s)"
      (\(s :: String) -> s == toString (toTextShort s))
#endif
    , testProperty "a == b ⇔ toByteStringStrict a == toByteStringStrict b"
      (\(a :: String) (b :: String) ->
          let p = a == b
              q = toByteStringStrict a == toByteStringStrict b
          in p == q)
    ]

hunitTest :: [TestTree]
hunitTest
  = [ testCase "toByteStringStrict 日本語" (toString (toByteStringStrict "日本語") @?= "日本語")
    , testCase "toString Text" (toString (T.pack "foo") @?= "foo")
#ifdef USE_TEXT_SHORT
    , testCase "toTextShort 日本語" (toString (toTextShort "日本語") @?= "日本語")
    , testCase "toTextShort ByteString" (toTextShort (toByteStringStrict "日本語") @?= toTextShort "日本語")
    , testCase "toTextShort ShortByteString" (toTextShort (toShortByteString "日本語") @?= toTextShort "日本語")
    , testCase "toTextShort lazy ByteString" (toTextShort (toByteStringLazy "日本語") @?= toTextShort "日本語")
    , testCase "toTextShort Text" (toTextShort (toTextStrict "日本語") @?= toTextShort "日本語")
    , testCase "toTextShort lazy Text" (toTextShort (toTextLazy "日本語") @?= toTextShort "日本語")
    , testCase "toTextShort ShortText" (toTextShort (toTextShort "日本語") @?= toTextShort "日本語")
    , testCase "toByteStringStrict ShortText" (toByteStringStrict (toTextShort "日本語") @?= toByteStringStrict "日本語")
    , testCase "toShortByteString ShortText" (toShortByteString (toTextShort "日本語") @?= toShortByteString "日本語")
    , testCase "toTextStrict ShortText" (toTextStrict (toTextShort "日本語") @?= toTextStrict "日本語")
    , testCase "toTextLazy ShortText" (toTextLazy (toTextShort "日本語") @?= toTextLazy "日本語")
    , testCase "toByteStringLazy ShortText" (toByteStringLazy (toTextShort "日本語") @?= toByteStringLazy "日本語")
#endif
    ]
