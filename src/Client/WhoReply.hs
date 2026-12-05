{-# Language TemplateHaskell, OverloadedStrings, BangPatterns #-}

{-|
Module      : Client.WhoReply
Description : Parsed replies from WHO
Copyright   : (c) TheDaemoness, 2023
License     : ISC
Maintainer  : emertens@gmail.com

Because WHOX allows for a LOT of fiddliness regarding parameters,
this is extracted from Client.State.Network and given its own module.
-}

module Client.WhoReply
  ( WhoReply
  , WhoReplyItem
  , WhoReplyContext
  , WhoReplyFlags
  , emptyWhoReply
  , newWhoReply
  , newWhoReplyContext
  , finishWhoReply
  , recordWhoReply
  , recordWhoXReply
  , mapJoinWhoFields
  , whoFilterText
  , isWhoReplyDone
  , wriPrefix
  
  -- Lenses
  , whoQuery
  , whoFields
  , whoToken
  , whoItems
  , whoUserInfo
  , whoIp
  , whoServer
  , whoFlags
  , whoMiscFlags
  , whoHops
  , whoIdleSecs
  , whoAcct
  , whoOpLvl
  , whoRealname
  , whoAway
  , whoOper
  , whoBot
  ) where

import           Client.Image.Message (cleanText)
import           Control.Lens
import           Control.Lens.Unsound (lensProduct) -- Don't worry about it. Ctrl+F SOUNDNESS.
import           Data.Char (isLetter)
import           Data.List (sort)
import           Data.Maybe (catMaybes, isNothing)
import           Data.Set (Set)
import qualified Data.Set as Set
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Lazy as LText
import           Irc.Identifier
import           Irc.UserInfo
import           Text.Read (readMaybe)

data WhoReply = WhoReply
  { _whoQuery  :: !(Text, Maybe Text)
  , _whoFields :: !(Set Char)
  , _whoToken  :: !String
  , _whoCtx    :: !(Maybe WhoReplyContext)
  , _whoItems  :: ![WhoReplyItem]
  }

data WhoReplyItem = WhoReplyItem
  { _whoUserInfo  :: !UserInfo
  , _whoAcct      :: !Identifier
  , _whoIp        :: !Text -- We don't have iproute; (Maybe IP) would be nice here.
  , _whoServer    :: !Identifier
  , _whoFlags     :: !(Maybe WhoReplyFlags)
  , _whoMiscFlags :: !Text
  , _whoHops      :: !(Maybe Int)
  , _whoIdleSecs  :: !String -- This can be a Maybe Int, but prettyTime takes a String.
  , _whoOpLvl     :: !Text
  , _whoRealname  :: !Text
  } deriving (Eq, Ord)

data WhoReplyFlags = WhoReplyFlags
  { _whoAway   :: !Bool
  , _whoOper   :: !Bool
  , _whoPrefix :: !Text
  , _whoBot    :: !Bool
  } deriving (Eq, Ord)

data WhoReplyContext = WhoReplyContext
  { whoPrefixes :: !(Set Char)
  , whoBotMode  :: !(Maybe Char)
  }

makeLenses ''WhoReply
makeLenses ''WhoReplyItem
makeLenses ''WhoReplyFlags

emptyWhoReply :: WhoReply
emptyWhoReply = WhoReply
  { _whoQuery = ("", Nothing)
  , _whoToken = ""
  , _whoFields = Set.empty
  , _whoCtx = Nothing
  , _whoItems = []
  }

newWhoReply :: WhoReplyContext -> Text -> String -> WhoReply
newWhoReply ctx query "" = set whoCtx (Just ctx) WhoReply
  { _whoQuery = (query, Nothing)
  , _whoToken = ""
  , _whoFields = Set.empty
  , _whoCtx = Nothing
  , _whoItems = []
  }
newWhoReply ctx query ('%':arg) = WhoReply
  { _whoQuery = (query, Just $ Text.pack ('%':arg))
  , _whoToken = if Set.member 't' fieldSet then token' else ""
  , _whoFields = fieldSet
  , _whoCtx = Just ctx
  , _whoItems = []
  }
  where
    fieldSet = Set.fromList fields
    (fields, token) = over _2 (drop 1) $ break (== ',') arg
    token' = if null token then "0" else token
newWhoReply ctx query arg = WhoReply
  { _whoQuery = (query, Just $ Text.pack arg)
  , _whoToken = ""
  , _whoFields = Set.empty
  , _whoCtx = Just ctx
  , _whoItems = []
  }

newWhoReplyContext :: [Char] -> Maybe Char -> WhoReplyContext
newWhoReplyContext prefixes botMode = WhoReplyContext
  { whoPrefixes = Set.fromList prefixes
  , whoBotMode = botMode
  }

isWhoReplyDone :: WhoReply -> Bool
isWhoReplyDone (WhoReply { _whoCtx = ctx }) = isNothing ctx

newWhoReplyFlags :: Bool -> WhoReplyFlags
newWhoReplyFlags away = WhoReplyFlags away False Text.empty False

extractFlags :: WhoReplyContext -> WhoReplyFlags -> String -> String -> (Maybe WhoReplyFlags, Text)
extractFlags _   flags miscFlags [] = (Just flags, Text.pack (reverse miscFlags))
extractFlags ctx flags miscFlags rest@(flag:rest')
  | flag == '*'                       = extractFlags ctx (set whoOper True flags) miscFlags rest'
  | any (== flag) (whoBotMode ctx)    = extractFlags ctx (set whoBot True flags) miscFlags rest'
  | Set.member flag (whoPrefixes ctx) = extractFlags ctx (over whoPrefix (Text.cons flag) flags) miscFlags rest'
  | isLetter flag                     = extractFlags ctx flags (flag:miscFlags) rest'
  -- If we're here, the server is doing something custom. Bail!
  | otherwise = (Just flags, Text.pack ((reverse miscFlags) ++ rest))

splitFlags :: WhoReplyContext -> String -> (Maybe WhoReplyFlags, Text)
splitFlags ctx ('G':rest) = extractFlags ctx (newWhoReplyFlags True)  [] rest
splitFlags ctx ('H':rest) = extractFlags ctx (newWhoReplyFlags False) [] rest
splitFlags _   rest       = (Nothing, Text.pack rest)

newWhoReplyItem :: WhoReplyItem
newWhoReplyItem = WhoReplyItem
  { _whoUserInfo  = UserInfo
    { userNick = mkId ""
    , userName = ""
    , userHost = ""
    }
  , _whoAcct      = ""
  , _whoIp        = "255.255.255.255"
  , _whoServer    = ""
  , _whoFlags     = Nothing
  , _whoMiscFlags = ""
  , _whoHops      = Nothing
  , _whoIdleSecs  = ""
  , _whoOpLvl     = "n/a"
  , _whoRealname  = ""
  }

finishWhoReply :: WhoReply -> WhoReply
finishWhoReply wr = wr { _whoCtx = Nothing, _whoItems = reverse $ sort (_whoItems wr) }

recordWhoReply :: [Text] -> WhoReply -> WhoReply
recordWhoReply [_, _, uname, host, server, nick, flags, hcrn] reply
  | Just ctx <- _whoCtx reply = reply { _whoItems = (wri ctx):_whoItems reply}
  | otherwise = reply
  where
    wri ctx = newWhoReplyItem
      { _whoUserInfo = UserInfo { userNick = mkId nick, userName = uname, userHost = host }
      , _whoServer = mkId server
      , _whoFlags = flags'
      , _whoMiscFlags = miscFlags
      , _whoHops = readMaybe $ Text.unpack hops
      , _whoRealname = Text.stripStart realname
      }
      where
        (hops, realname) = Text.break (== ' ') hcrn
        (flags', miscFlags) = splitFlags ctx (Text.unpack flags)
recordWhoReply _ reply = reply

-- | Field names for WHOX replies in order, excluding 't'.
whoXReplyFields :: [Char]
whoXReplyFields = "cuihsnfdlaor"

recordWhoXReply :: [Text] -> WhoReply -> WhoReply
recordWhoXReply []       reply = reply
recordWhoXReply [_]      reply = reply
recordWhoXReply (_:(args@(argFirst:argsRest))) reply
  | Just ctx <- _whoCtx reply
  , _whoToken reply == "" = withWri ctx args
  | Just ctx <- _whoCtx reply
  , _whoToken reply == Text.unpack argFirst = withWri ctx $ argsRest
  | otherwise = reply
  where
    fields = filter ((flip Set.member) (_whoFields reply)) whoXReplyFields
    withWri ctx args' = reply { _whoItems = recordWhoXReply' ctx (zip args' fields) newWhoReplyItem:_whoItems reply}

recordWhoXReply' :: WhoReplyContext -> [(Text, Char)] -> WhoReplyItem -> WhoReplyItem
recordWhoXReply' _ [] = id
recordWhoXReply' ctx ((arg, kind):rest) = recordWhoXReply' ctx rest . updateFn
  where
    updateFn = case kind of
      'a' -> set whoAcct (mkId arg)
      -- Skip c
      'd' -> set whoHops (readMaybe $ Text.unpack arg)
      -- SOUNDNESS: whoFlags and whoMiscFlags project disjoint parts of WhoReplyItem
      'f' -> set (lensProduct whoFlags whoMiscFlags) flagsSplit
      'h' -> set (whoUserInfo . uiHost) arg
      'i' -> set whoIp arg
      'l' -> set whoIdleSecs (Text.unpack arg)
      'n' -> set (whoUserInfo . uiNick) (mkId arg)
      'o' -> set whoOpLvl arg
      'r' -> set whoRealname arg
      's' -> set whoServer (mkId arg)
      'u' -> set (whoUserInfo . uiName) arg
      _   -> id
    flagsSplit = splitFlags ctx (Text.unpack arg)

wriPrefix :: WhoReplyItem -> Text
wriPrefix wri = maybe Text.empty (view whoPrefix) (view whoFlags wri)

-- Map non-default field values and join them into a list.
mapJoinWhoFields :: WhoReplyItem ->
  (UserInfo -> a) ->
  (Identifier -> a) ->
  (Text -> a) ->
  (Identifier -> a) ->
  (WhoReplyFlags -> a) ->
  (Text -> a) ->
  (Int -> a) ->
  (String -> a) ->
  (Text -> a) ->
  (Text -> a) ->
  [a]
mapJoinWhoFields wri userinfo acct ip server flags miscFlags hops idle oplvl gecos = reverse $
  addFieldIf (require notNull . view whoRealname) gecos $
  addFieldIf (require (/= "n/a") . view whoOpLvl) oplvl $
  addFieldIf (require notNullOrZero . view whoIdleSecs) idle $
  addFieldIf (\n -> view whoHops n >>= require (> 0)) hops $
  addFieldIf (require notNull . view whoMiscFlags) miscFlags $
  addFieldIf (\n -> view whoFlags n) flags $
  addFieldIf (require (notNull . idText) . view whoServer) server $
  addFieldIf (require (/= "255.255.255.255") . view whoIp) ip $
  addFieldIf (require (/= "") . view whoAcct) acct
  [userinfo $ view whoUserInfo wri]
  where
    addFieldIf :: (WhoReplyItem -> Maybe a) -> (a -> b) -> [b] -> [b]
    addFieldIf getF mapF list = case getF wri of
      Just v -> mapF v:list
      Nothing -> list
    notNull = not . Text.null
    notNullOrZero ""  = False
    notNullOrZero "0" = False
    notNullOrZero _   = True
    require f v
      | f v = Just v
      | otherwise = Nothing

whoFilterText :: WhoReplyItem -> LText.Text
whoFilterText entry = LText.fromChunks $ concat $ mapJoinWhoFields entry
  (\x -> [wriPrefix entry, renderUserInfo x])
  (\x -> if x /= "0" then [" $a:", idText x] else [ " $~a"])
  (\x -> [" ip: ", x])
  (\x -> [" server: ", idText x])
  (\x -> catMaybes
    [ not (_whoAway x || _whoBot x) `toMaybe` " here"
    , _whoAway x `toMaybe` " away"
    , _whoOper x `toMaybe` " oper"
    , _whoBot x `toMaybe` " bot"
    ])
  (\x -> [" flags: ", x])
  (\x -> [" hops: ", Text.pack $ show x])
  (\x -> [" idle: ", Text.pack x])
  (\x -> [" oplvl: ", x])
  (\x -> [" gecos: ", cleanText x])
  where toMaybe cond value = if cond then Just value else Nothing

