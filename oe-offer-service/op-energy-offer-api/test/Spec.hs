{-- | What an offer id is allowed to be.
 -
 - An id names a row, whose key is a 64-bit integer, and it reaches this
 - service as text -- in a capture, in a query parameter and in a JSON
 - body. The shape is checked in one place, 'everifyOfferID', and both
 - instances go through it, so each of the three doors answers the same
 - way. The bound is the boundary, which is easy to get wrong: one past
 - the largest key is still digits, and still parses as a number, so
 - nothing but the comparison refuses it.
 -}
{-# LANGUAGE OverloadedStrings          #-}
module Main (main) where

import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Aeson as Aeson
import           Servant.API
                 ( parseQueryParam, parseUrlPiece, toQueryParam
                 )
import           Test.Hspec

import           Data.OpEnergy.Offer.API.V1.OfferID
                 ( OfferID(..)
                 , everifyOfferID
                 , maxOfferID
                 )

-- | the id as a JSON string, which is how a body carries it
fromJSONText :: Text -> Either String OfferID
fromJSONText t = case Aeson.fromJSON (Aeson.String t) of
  Aeson.Success offerID -> Right offerID
  Aeson.Error err -> Left err

-- | True where the given text is refused by every door: the verifier, the
-- capture and query parameter, and a JSON body
refusedEverywhere :: Text -> Bool
refusedEverywhere t =
  isLeft (everifyOfferID t)
    && isLeft (parseUrlPiece t :: Either Text OfferID)
    && isLeft (parseQueryParam t :: Either Text OfferID)
    && isLeft (fromJSONText t)
  where
    isLeft :: Either a b -> Bool
    isLeft = either (const True) (const False)

-- | the id each door reads out of the given text, where all four agree
acceptedEverywhere :: Text -> Maybe OfferID
acceptedEverywhere t = case
    ( everifyOfferID t
    , parseUrlPiece t :: Either Text OfferID
    , parseQueryParam t :: Either Text OfferID
    , fromJSONText t
    ) of
  (Right a, Right b, Right c, Right d)
    | a == b, b == c, c == d -> Just a
  _ -> Nothing

main :: IO ()
main = hspec $ do
  describe "OfferID" $ do
    it "reads an id of one digit" $
      acceptedEverywhere "1" `shouldBe` Just (OfferID "1")

    it "reads an ordinary id" $
      acceptedEverywhere "4096" `shouldBe` Just (OfferID "4096")

    it "keeps the text it was given, rather than a number it read" $
      fmap unOfferID (acceptedEverywhere "4096") `shouldBe` Just "4096"

    it "reads the largest id a 64-bit key can hold" $
      acceptedEverywhere (T.pack (show maxOfferID))
        `shouldBe` Just (OfferID (T.pack (show maxOfferID)))

    it "refuses the number one past that key" $
      refusedEverywhere (T.pack (show (maxOfferID + 1))) `shouldBe` True

    it "refuses a number of forty digits" $
      refusedEverywhere (T.replicate 40 "9") `shouldBe` True

    it "refuses zero, as no key is zero" $
      refusedEverywhere "0" `shouldBe` True

    it "refuses a negative number" $
      refusedEverywhere "-1" `shouldBe` True

    it "refuses an empty id" $
      refusedEverywhere "" `shouldBe` True

    it "refuses digits with anything after them" $
      refusedEverywhere "12a" `shouldBe` True

    it "refuses a decimal point" $
      refusedEverywhere "1.0" `shouldBe` True

    it "refuses surrounding space" $ do
      refusedEverywhere " 12" `shouldBe` True
      refusedEverywhere "12 " `shouldBe` True

    it "refuses a number, which is not written in decimal" $
      refusedEverywhere "0x10" `shouldBe` True

    it "gives back the text it accepted, so a link round-trips" $
      fmap toQueryParam (acceptedEverywhere "77") `shouldBe` Just "77"

    it "says what it wanted, when it refuses a shape" $
      everifyOfferID "0" `shouldBe` Left "OfferID must be a positive integer"

    it "says the bound is the reason, when the bound is the reason" $
      everifyOfferID (T.pack (show (maxOfferID + 1)))
        `shouldBe` Left "OfferID is larger than the largest offer there can be"
