{-- | One page of a longer list, with what is needed to show numbered
 - pages: which page this is, how big a page is and how many records there
 - are in total.
 -
 - V1 has a paging result of its own,
 - 'Data.OpEnergy.Account.API.V1.PagingResult.PagingResult'. It carries the
 - next page and no total, so a client of it can step forward but cannot
 - say how many pages there are. This is the V2 one, which carries the
 - total, so an endpoint, which answers a page, does not have to bring a
 - result type of its own along with it.
 -}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE DuplicateRecordFields      #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE OverloadedLists            #-}
module Data.OpEnergy.Account.API.V2.PagingResult
  ( PagingResult(..)
  ) where

import           Data.Swagger
import           Control.Lens
import           GHC.Generics
import           Data.Maybe                 (fromMaybe)
import           Data.Proxy                 (Proxy(..))
import           Data.Typeable              (Typeable)
import           Data.Word                  (Word32, Word64)
import           Data.Aeson

-- | one page of a longer list, and the whole of what it is a page of
data PagingResult a = PagingResult
  { results :: [ a ]
  , page :: Word32
    -- ^ which page this is, counted from 0
  , pageSize :: Word32
  , totalCount :: Word64
    -- ^ every record there is, so a client can show page numbers
  }
  deriving (Show, Generic, Typeable)

instance ToJSON a => ToJSON (PagingResult a)
instance FromJSON a => FromJSON (PagingResult a)
-- | written out rather than derived, so that the schema is named after the
-- record it pages -- one name per element type rather than one name for
-- all of them -- and so that the four properties a client reads are
-- spelled out here
instance ToSchema a => ToSchema (PagingResult a) where
  declareNamedSchema proxy = do
    NamedSchema mrecordName _ <- declareNamedSchema (recordProxy proxy)
    resultsRef <- declareSchemaRef (listProxy (recordProxy proxy))
    pageRef <- declareSchemaRef (Proxy :: Proxy Word32)
    totalCountRef <- declareSchemaRef (Proxy :: Proxy Word64)
    return $ NamedSchema
      (Just ("PagingResult" <> fromMaybe "" mrecordName)) $ mempty
      & type_ ?~ SwaggerObject
      & description ?~ "One page of a longer list, newest first, with the \
                       \total count beside it so a client can show \
                       \numbered pages"
      & properties .~
        [ ("results", resultsRef)
        , ("page", pageRef)
        , ("pageSize", pageRef)
        , ("totalCount", totalCountRef)
        ]
      & required .~
        [ "results"
        , "page"
        , "pageSize"
        , "totalCount"
        ]
    where
      -- needed to satisfy the type checker, as V1's PagingResult does
      recordProxy :: Proxy (PagingResult b) -> Proxy b
      recordProxy _ = Proxy
      listProxy :: Proxy b -> Proxy [b]
      listProxy _ = Proxy
