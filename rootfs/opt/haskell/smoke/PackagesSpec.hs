{-# LANGUAGE DataKinds, DerivingStrategies, FlexibleInstances, GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving, MultiParamTypeClasses, OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes, StandaloneDeriving, TemplateHaskell, TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
module PackagesSpec (spec) where

import Control.Lens ((&), (.~), (^.), _1)
import Control.Monad.State.Strict (execState, modify)
import Control.Monad.Trans.Maybe (runMaybeT, MaybeT(..))
import qualified Data.Attoparsec.Text as A
import qualified Data.Heap as Heap
import Data.Numbers.Primes (isPrime, primeFactors, primes)
import qualified Data.List.Infinite as Inf
import Data.List.Split (splitOn)
import qualified Data.Text as T
import qualified Data.Vector as V
import Data.Void (Void)
import qualified Language.Haskell.Exts as H
import Database.Persist
import Database.Persist.Sqlite
import Database.Persist.TH
import Faker (generateNonDeterministic)
import qualified Faker.Name as FakerName
import System.Random (mkStdGen, randomRs)
import Test.Hspec
import Test.Hspec.Attoparsec ()
import Test.Hspec.Megaparsec ()
import Test.Hspec.Contrib.HUnit ()
import Test.HUnit.Approx ()
import Test.Hspec.Codewars
import Test.QuickCheck
import qualified Text.Megaparsec as M
import qualified Text.Megaparsec.Char as MC
import qualified Text.Parsec as P
import qualified Text.Regex.PCRE as PCRE
import qualified Text.Regex.Posix as POSIX
import qualified Text.Regex.TDFA as TDFA

share [mkPersist sqlSettings, mkMigrate "migrateAll"] [persistLowerCase|
Widget
    name T.Text
    deriving Show Eq
|]

spec :: Spec
spec = describe "9.14.1 package compatibility" $ do
  it "uses attoparsec and text" $
    A.parseOnly A.decimal "42" `shouldBe` Right (42 :: Int)
  it "uses megaparsec" $
    M.parse (MC.string "hello" :: M.Parsec Void T.Text T.Text) "input" "hello" `shouldBe` Right "hello"
  it "uses parsec" $
    P.parse (P.string "hello") "input" ("hello" :: String) `shouldBe` Right "hello"
  it "uses lens" $
    ((1, ()) & _1 .~ (2 :: Int)) ^. _1 `shouldBe` 2
  it "uses vector" $
    V.sum (V.fromList [1,2,3 :: Int]) `shouldBe` 6
  it "uses split" $
    splitOn "," "a,b" `shouldBe` ["a", "b"]
  it "uses mtl" $
    execState (modify (+1)) (3 :: Int) `shouldBe` 4
  it "uses transformers" $
    runMaybeT (MaybeT (pure (Just 42))) `shouldReturn` Just (42 :: Int)
  it "uses random" $
    length (take 5 (randomRs (1,10 :: Int) (mkStdGen 1))) `shouldBe` 5
  it "uses PCRE native linkage" $
    (("abc123" :: String) PCRE.=~ ("[0-9]+" :: String) :: String) `shouldBe` "123"
  it "uses POSIX regex" $
    (("abc123" :: String) POSIX.=~ ("[0-9]+" :: String) :: String) `shouldBe` "123"
  it "uses TDFA regex" $
    (("abc123" :: String) TDFA.=~ ("[0-9]+" :: String) :: String) `shouldBe` "123"
  it "parses classic Haskell" $
    case H.parseModule "module Solution where\nanswer = 42\n" of
      H.ParseOk _ -> pure ()
      H.ParseFailed loc msg -> expectationFailure (show loc ++ ": " ++ msg)
  it "uses Codewars approximate comparison" $
    sqrt 2 `shouldBeApprox` (1.4142135 :: Double)
  it "uses QuickCheck" $ property $ \n -> reverse (reverse n) == (n :: [Int])
  it "uses heaps" $
    Heap.minimum (Heap.fromList [5, 3, 8 :: Int]) `shouldBe` 3
  it "uses primes" $ do
    take 5 primes `shouldBe` [2, 3, 5, 7, 11 :: Int]
    isPrime (97 :: Int) `shouldBe` True
    primeFactors (360 :: Int) `shouldBe` [2, 2, 2, 3, 3, 5]
  it "uses fakedata and its bundled locale data" $ do
    name <- generateNonDeterministic FakerName.name
    T.null name `shouldBe` False
  it "uses infinite-list" $
    Inf.take 5 (Inf.iterate (* 2) 1) `shouldBe` [1, 2, 4, 8, 16 :: Int]
  it "uses persistent Template Haskell and SQLite" $
    runSqlite ":memory:" (do
      runMigration migrateAll
      key <- insert (Widget "cw12")
      get key) `shouldReturn` Just (Widget "cw12")
