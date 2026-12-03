{-- | A moderator removes a message from the trade chat.
 -
 - The copy is read first, then telegram is asked, and the copy is marked
 - last. Reading first because this endpoint removes a message from the
 - website's feed: one the feed is not showing is refused rather than
 - deleted in telegram, which also keeps a message, the mirror has read
 - and not yet written, from being deleted and then written back.
 -
 - If telegram refuses -- which it does once a message is about two days
 - old -- the copy is left alone and the moderator is told, because the
 - message is still in the group where everybody is reading it. A feed,
 - which hid what the group still shows, would tell the moderator they had
 - dealt with something they had not.
 -}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE TemplateHaskell            #-}
module OpEnergy.Offer.Server.V2.TelegramAPI.DeleteMessage
  ( deleteMessageHandler
  , deleteMessage
  ) where

import           Control.Monad (when)
import           Control.Monad.IO.Class (liftIO)
import           Data.Maybe (isNothing)
import           Control.Monad.Logger (logError)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Except (ExceptT(..), throwE)
import           Control.Monad.Trans.Reader (ask)

import           Database.Persist ((==.), selectFirst)
import           Servant (NoContent(..))

import qualified Data.OpEnergy.Account.API.V1.Account as AccountAPI
import           Data.OpEnergy.Offer.API.V1.LiveMessage (LiveMessage(..))
import qualified Data.Text as Text
import           Data.Text.Show (tshow)

import           Data.OpEnergy.Offer.API.V1.TelegramMessageID
                 ( TelegramMessageID(..)
                 , telegramMessageIDNumber
                 )

import           OpEnergy.Offer.Server.V1.Class
                 ( AppM, State(..), runLogging, profile, withDBTransaction)
import           OpEnergy.Offer.Server.V1.Config
                 ( Config(..)
                 , TelegramBotToken(..)
                 )
import           OpEnergy.Offer.Server.V1.LiveEvent (LiveEvent(..))
import           OpEnergy.Offer.Server.V1.TelegramMessage
                 ( EntityField(..)
                 , markTelegramMessageDeletedTx
                 )
import qualified OpEnergy.Offer.Server.V1.Telegram.Client as Telegram
import           OpEnergy.Offer.Server.V1.Time (getCurrentTimeDB)
import           OpEnergy.Offer.Server.V1.WebSocketService
                 ( publishLiveEvent
                 , withTelegramChatOrderE
                 )
import           OpEnergy.Offer.Server.V2.TelegramAPI.CheckModerator
                 ( checkModerator)
import           OpEnergy.Error
                 ( CallstackError, eitherThrowJSON
                 , exceptTMaybeT, invalidRequest, runExceptPrefixT
                 , telegramMessageNotDeletable
                 , telegramMessageNotMirrored, telegramNotConfigured
                 )

-- | POST a removal of one message
deleteMessageHandler
  :: TelegramMessageID
  -> AccountAPI.AccountToken
  -> AppM NoContent
deleteMessageHandler messageId' token =
    let name = "V2.TelegramAPI.DeleteMessage.deleteMessageHandler"
    in profile name $ eitherThrowJSON
      ( runLogging . $(logError))
      $ deleteMessage messageId' token

-- | business logic for removing a message
deleteMessage
  :: TelegramMessageID
  -> AccountAPI.AccountToken
  -> AppM (Either CallstackError NoContent)
deleteMessage messageIdV token =
    let name = "V2.TelegramAPI.DeleteMessage.deleteMessage"
    in profile name $ runExceptPrefixT name $ do
  moderatorUUID <- checkModerator token
  State{ telegramManager = manager
       , config = Config
           { configTelegramAPIURL = apiURL
           , configTelegramBotToken = mBotToken
           , configTelegramChatId = mChatId
           }
       } <- lift ask
  botToken <- exceptTMaybeT telegramNotConfigured $! return mBotToken
  chatId' <- exceptTMaybeT telegramNotConfigured $! return mChatId
  -- verified where it arrived, so this never refuses in practice; it is
  -- an exceptTMaybeT rather than a fallback number so that it could never
  -- quietly name a different message than the caller asked about
  messageId' <- exceptTMaybeT (invalidRequest "that is not a message id")
    $! return (telegramMessageIDNumber messageIdV)
  -- the feed has to be showing it before telegram is asked. A message,
  -- which this service has not mirrored yet -- a poll has read it from
  -- telegram and not yet written it -- would be removed in telegram,
  -- marked in nothing, announced as deleted, and then written and
  -- announced by that poll: removed text appearing in the feed. The lock
  -- further down cannot cover that, as telegram is asked before it is
  -- taken. There is also nothing to moderate in a message the website
  -- never showed, so this is what the endpoint is for either way
  mmirrored <- ExceptT $ withDBTransaction "V2.TelegramAPI.DeleteMessage.read"
    $ selectFirst
      [ TelegramGroupMessageChatId ==. chatId'
      , TelegramGroupMessageMessageId ==. messageId'
      , TelegramGroupMessageDeletedAt ==. Nothing
      ]
      []
  when (isNothing mmirrored) $ throwE telegramMessageNotMirrored
  -- then telegram, and only once it has actually removed the message is
  -- the copy marked below: the feed never hides what the group still
  -- shows. An unreachable telegram, or one answering with a status alone,
  -- is an outage rather than a refusal and is reported as one.
  --
  -- withTelegramSaying and not withTelegram, because telegram refuses
  -- with a 4xx and its reason in the body, and the reason is the whole of
  -- what the branch below decides on. withTelegram would answer the
  -- status alone, so every refusal -- the old message included -- would
  -- arrive here as an outage and the 409 could never be reached
  response <- ExceptT $ liftIO $ Telegram.withTelegramSaying manager apiURL
    $ Telegram.deleteMessage
        (Telegram.BotPath (unTelegramBotToken botToken))
        (Telegram.ChatMessageRequest chatId' messageId')
  -- telegram answering and saying no about this message is what it does
  -- once a message is about two days old, and that is what the 409 of this
  -- endpoint describes. Everything else it refuses for -- the bot is no
  -- longer an administrator of the group, the group is gone, the request
  -- was rate limited -- is an outage of ours, and answering those as an
  -- old message would file an operational failure under "nothing to be
  -- done about it"
  case Telegram.resultOf response of
    Right _ -> return ()
    Left err
      | tooOldToDelete (Telegram.telegramDescription response) ->
          throwE telegramMessageNotDeletable
      | otherwise -> throwE err
  now <- getCurrentTimeDB
  -- the write and the announcing of it under the lock the mirror takes as
  -- well: the mirror writes a message or an edit and publishes it the same
  -- way, and interleaved the two put that message on a connection after
  -- this deletion of it, which would restore text a moderator has removed.
  -- The message ids cannot order them, as both name the same message
  --
  -- telegram's call above stays outside it: this asks telegram first and
  -- only marks the copy once telegram has agreed, and holding a lock
  -- across that round trip would serialise the chat behind it
  withTelegramChatOrderE $ do
    marked <- ExceptT $ withDBTransaction "V2.TelegramAPI.DeleteMessage"
      $ markTelegramMessageDeletedTx chatId' messageId' moderatorUUID now
    -- announced only where this call is what removed it. The read above
    -- happens before telegram is asked, so the reconciliation sweep can
    -- have marked the same message in between -- and announcing it again
    -- would say the removal twice
    when (marked > 0)
      -- built from the number rather than from the text, which arrived:
      -- every other producer of a message id spells it that way, and a
      -- reader matching this against the feed would miss a message, which
      -- was asked about under a spelling of its own -- "0004211" for
      -- 4211, say
      $ lift $ publishLiveEvent $! LiveEvent
          { liveEventMessage =
              LiveMessageTelegramDeleted
                (TelegramMessageID (tshow messageId'))
          , liveEventBalances = []
          }
  return NoContent
  where
    -- telegram says so in words rather than in a code of its own: every
    -- refusal it makes is a 400 with a description, and this is the one,
    -- which means the message is past the window it deletes within
    tooOldToDelete =
      maybe False (Text.isInfixOf "message can't be deleted" . Text.toLower)
