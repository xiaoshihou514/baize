{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}

-- 提供商：认证、模型列表与各项操作的拥有者，对应上游 models.ts 的 Provider 与 createProvider。
--
-- 一个提供商的聊天实现有两种形态：
--
--   * 『UniversalChat』对任意 API 的模型都适用（例如 faux 提供商），它只能使用公共选项；
--   * 『ChatByApi』是按 API 分派的表。表里每一项带着它的 API 见证，分派时用『sameApi』
--     取得"模型的 API 就是这一项的 API"的类型证明，于是选项按该 API 的专属类型原样交给实现，
--     不需要任何类型转换。表里没有某个 API 时，请求得到一个流错误。
module Baize.Provider
  ( -- * API 实现
    ChatApi (..)
  , SomeChatApi (..)
  , someChatApi
  , ChatImpl (..)
  , ImagesApi (..)
  , ClassifierApi' (..)
  , DeferredFetcher (..)
  , DeferredCanceller (..)
    -- * 模型存储
  , ModelsStoreEntry (..)
  , ModelsStore (..)
  , newInMemoryModelsStore
    -- * 刷新
  , ModelsPublication (..)
  , RefreshModelsContext (..)
  , RefreshModelsAuth (..)
    -- * 提供商
  , Provider (..)
  , providerChatModels
  , CreateProviderOptions (..)
  , createProviderOptions
  , createProvider
  , lookupChatApi
  , modelTypeKey
  ) where

import Baize.Abort
import Baize.Api
import Baize.Auth.Types
import Baize.Errors
import Baize.EventStream
import Baize.Options
import Baize.Results (classifierErrorResult, imageErrorResult)
import Baize.Time (nowMillis)
import Baize.Types
import Control.Exception
import Control.Monad (unless, when)
import Data.Maybe (isJust)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Type.Equality ((:~:) (Refl))

-- API 实现

-- | 一个聊天 API 的实现，对应上游的 ProviderStreams。选项按该 API 的专属类型给出。
data ChatApi (api :: ApiKind) = ChatApi
  { chatStream :: Model api -> TranscriptContext -> ApiStreamOptions api -> IO (EventStream 'Pending)
  , chatStreamSimple :: Model api -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
  , chatFetchDeferred :: Maybe (Model api -> DeferredHandle -> DeferredFetchOptions -> IO (EventStream 'Pending))
  -- ^ 取回延迟响应；不支持时为 Nothing。
  , chatCancelDeferred :: Maybe (Model api -> DeferredHandle -> DeferredFetchOptions -> IO ())
  -- ^ 尽力取消延迟响应。
  }

-- | 带着 API 见证的聊天实现。
data SomeChatApi where
  SomeChatApi :: KnownApi api => ApiWitness api -> ChatApi api -> SomeChatApi

-- | 把一个已知 API 的实现装进表项。
someChatApi :: forall api. KnownApi api => ChatApi api -> SomeChatApi
someChatApi = SomeChatApi (apiWitness @api)

-- | 提供商的聊天实现。
data ChatImpl
  = NoChat
  -- ^ 只有图像或分类模型的提供商。
  | UniversalChat (forall api. KnownApi api => ChatApi api)
  -- ^ 一个实现适用于全部聊天模型。
  | ChatByApi [SomeChatApi] (Map.Map Text (ChatApi 'CustomApi))
  -- ^ 按模型的 API 分派：已知 API 的表，以及按名字登记的自定义 API。

-- | 图像生成的实现。失败不抛异常，而是返回停止原因为 error 的结果。
newtype ImagesApi = ImagesApi
  { generateImagesWith :: ImageModel -> ImagesContext -> ImagesOptions -> IO AssistantImages
  }

-- | 分类的实现。失败不抛异常，而是返回停止原因为 error 的结果。
newtype ClassifierApi' = ClassifierApi'
  { classifyWith :: ClassifierModel -> ClassifierContext -> ClassifierOptions -> IO ClassifierResult
  }

-- | 对任意已知 API 的模型取回延迟响应。
newtype DeferredFetcher = DeferredFetcher
  { runDeferredFetcher :: forall api. KnownApi api => Model api -> DeferredHandle -> DeferredFetchOptions -> IO (EventStream 'Pending)
  }

-- | 对任意已知 API 的模型取消延迟响应。
newtype DeferredCanceller = DeferredCanceller
  { runDeferredCanceller :: forall api. KnownApi api => Model api -> DeferredHandle -> DeferredFetchOptions -> IO ()
  }

-- | 在表里找模型所属 API 的实现，并给出类型证明。
lookupChatApi :: forall api. KnownApi api => ChatImpl -> Model api -> Maybe (ChatApi api)
lookupChatApi impl model = case impl of
  NoChat -> Nothing
  UniversalChat universal -> Just universal
  ChatByApi table customs -> case modelApiTag model of
    WCustomApi -> case model of
      CustomModel name _ -> Map.lookup name customs
      KnownModel {} -> Nothing
    witness -> firstMatch witness table
  where
    firstMatch :: ApiWitness api -> [SomeChatApi] -> Maybe (ChatApi api)
    firstMatch _ [] = Nothing
    firstMatch witness (SomeChatApi entryWitness entry : rest) = case sameApi entryWitness witness of
      Just Refl -> Just entry
      Nothing -> firstMatch witness rest

-- 模型存储

-- | 持久化的动态模型目录。
data ModelsStoreEntry = ModelsStoreEntry
  { entryModels :: [AnyModel]
  -- ^ 各类型的模型。
  , entryLastModified :: Maybe Int
  -- ^ 远端目录 Last-Modified 头的 Unix 时间戳。
  , entryCheckedAt :: Maybe Int
  -- ^ 上次完成远端检查的 Unix 时间戳。
  , entryEtag :: Maybe Text
  -- ^ 远端目录 ETag 头的原样值，作为 If-None-Match 发回。
  }

-- | 按提供商 id 存放的持久化模型目录。
data ModelsStore = ModelsStore
  { modelsStoreRead :: Text -> AbortSignal -> IO (Maybe ModelsStoreEntry)
  , modelsStoreWrite :: Text -> ModelsStoreEntry -> AbortSignal -> IO ()
  , modelsStoreDelete :: Text -> AbortSignal -> IO ()
  }

-- | 内存中的模型存储。
newInMemoryModelsStore :: IO ModelsStore
newInMemoryModelsStore = do
  entries <- newIORef Map.empty
  pure
    ModelsStore
      { modelsStoreRead = \providerId signal -> throwIfAborted signal >> Map.lookup providerId <$> readIORef entries
      , modelsStoreWrite = \providerId entry signal -> throwIfAborted signal >> modifyIORef' entries (Map.insert providerId entry)
      , modelsStoreDelete = \providerId signal -> throwIfAborted signal >> modifyIORef' entries (Map.delete providerId)
      }

-- 刷新

-- | 一次发布：可选的持久化变更，以及同步的内存状态更新。
data ModelsPublication = ModelsPublication
  { publishPersist :: Maybe (Maybe ModelsStoreEntry)
  -- ^ Nothing 不改存储；Just Nothing 删除；Just (Just e) 写入。
  , publishUpdate :: Maybe (IO ())
  -- ^ 在持久化之后、同步运行的内存目录更新。
  }

-- | 刷新网络阶段需要什么。
data RefreshModelsAuth
  = RefreshWithCredential
  -- ^ 取得有效的凭据，过期的 OAuth 令牌先刷新。
  | RefreshWhenConfigured
  -- ^ 只要求提供商已配置；目录由别处提供（例如 pi.dev），不刷新 OAuth，凭据为 Nothing。
  deriving (Eq, Show)

-- | 交给提供商刷新实现的上下文。
data RefreshModelsContext = RefreshModelsContext
  { refreshCredential :: Maybe Credential
  -- ^ 有效的凭据。OAuth 凭据在网络访问之前已经刷新。
  , refreshStored :: Maybe ModelsStoreEntry
  -- ^ 这一阶段开始前存储里的目录快照。
  , refreshPublish :: ModelsPublication -> IO Bool
  -- ^ 带代次检查的发布：被更新的刷新取代或已取消时返回 False 且什么都不做。
  , refreshAllowNetwork :: !Bool
  -- ^ 只用缓存初始化时为 False。
  , refreshForce :: !Bool
  -- ^ 跳过提供商的新鲜度检查，立即获取。
  , refreshSignal :: !AbortSignal
  , refreshBaseUrl :: Maybe Text
  -- ^ 已登记提供商的 baseUrl，含外层包装应用的配置覆盖。
  }

-- 提供商

-- | 提供商：运行时的单位，拥有 id、名称、认证、模型列表与它的模型支持的操作。
data Provider = Provider
  { providerId :: !Text
  , providerName :: !Text
  , providerBaseUrl :: Maybe Text
  , providerHeaders :: Maybe ProviderHeaders
  , providerAuth :: ProviderAuth
  , providerAllModels :: IO [AnyModel]
  -- ^ 当前已知的各类型模型。静态提供商返回目录；动态提供商返回上次刷新后的列表。不得抛异常。
  , providerRefreshModels :: Maybe (RefreshModelsContext -> IO ())
  -- ^ 动态提供商：恢复存储的目录，可选地取更新的列表。
  , providerRefreshModelsAuth :: RefreshModelsAuth
  , providerFilterModels :: Maybe ([SomeModel] -> Maybe Credential -> [SomeModel])
  -- ^ 按凭据决定哪些聊天模型可用。
  , providerFilterAllModels :: Maybe ([AnyModel] -> Maybe Credential -> [AnyModel])
  -- ^ 按凭据决定各类型中哪些模型可用。
  , providerChat :: ChatImpl
  , providerFetchDeferred :: Maybe DeferredFetcher
  , providerCancelDeferred :: Maybe DeferredCanceller
  , providerGenerateImages :: Maybe ImagesApi
  , providerClassify :: Maybe ClassifierApi'
  }

-- | 提供商当前的聊天模型。
providerChatModels :: Provider -> IO [SomeModel]
providerChatModels provider = do
  models <- providerAllModels provider
  pure [model | AnyChat model <- models]

-- | 『createProvider』的参数。
data CreateProviderOptions = CreateProviderOptions
  { cpId :: !Text
  , cpName :: Maybe Text
  -- ^ 显示名，默认是 id。
  , cpBaseUrl :: Maybe Text
  , cpHeaders :: Maybe ProviderHeaders
  , cpAuth :: ProviderAuth
  , cpModels :: [AnyModel]
  -- ^ 静态的基线模型（纯动态提供商为空）。
  , cpFetchModels :: Maybe (RefreshModelsContext -> IO [AnyModel])
  -- ^ 取动态的模型覆盖层。
  , cpFilterModels :: Maybe ([SomeModel] -> Maybe Credential -> [SomeModel])
  , cpFilterAllModels :: Maybe ([AnyModel] -> Maybe Credential -> [AnyModel])
  , cpChat :: ChatImpl
  , cpImages :: Map.Map Text ImagesApi
  -- ^ 按模型的 api 登记的图像生成实现。
  , cpClassifiers :: Map.Map Text ClassifierApi'
  -- ^ 按模型的 api 登记的分类实现。
  }

-- | 只有 id、认证与聊天实现的参数，其余为空。
createProviderOptions :: Text -> ProviderAuth -> ChatImpl -> CreateProviderOptions
createProviderOptions providerId auth chat =
  CreateProviderOptions
    { cpId = providerId
    , cpName = Nothing
    , cpBaseUrl = Nothing
    , cpHeaders = Nothing
    , cpAuth = auth
    , cpModels = []
    , cpFetchModels = Nothing
    , cpFilterModels = Nothing
    , cpFilterAllModels = Nothing
    , cpChat = chat
    , cpImages = Map.empty
    , cpClassifiers = Map.empty
    }

-- | 模型在其提供商内的唯一键：类型与 id。
modelTypeKey :: AnyModel -> (ModelType, Text)
modelTypeKey model = (modelInfoType model, modelInfoId model)

-- | 由各部分构造一个提供商。内置提供商与 models.json 的自定义提供商都经过这里。
--
-- 聊天、图像、分类三种实现至少要有一种，空表也不算；否则抛出 ModelsError provider。
-- 有『cpFetchModels』时提供商是动态的：刷新先恢复存储的目录，再在允许网络时获取新列表，
-- 新列表按（类型，id）覆盖基线，丢弃本版本不认识的类型。
createProvider :: CreateProviderOptions -> IO Provider
createProvider input = do
  let hasChat = case cpChat input of
        NoChat -> False
        ChatByApi table customs -> not (null table && Map.null customs)
        UniversalChat _ -> True
  unless (hasChat || not (Map.null (cpImages input)) || not (Map.null (cpClassifiers input))) $
    throwIO (modelsError ErrProvider ("Provider " <> cpId input <> ": at least one of \"api\", \"images\", or \"classifiers\" is required."))
  -- 合并在发布时做一次，而不是每次读取都做：读取模型在热路径上。
  current <- newIORef (cpModels input)
  let setDynamicModels dynamic = writeIORef current (overlayModels (cpModels input) dynamic)
      refresh fetchModels context = do
        restored <- case refreshStored context of
          Nothing -> pure True
          Just stored -> do
            let models = [model | model <- entryModels stored, modelInfoProvider model == cpId input]
            refreshPublish context (ModelsPublication Nothing (Just (setDynamicModels models)))
        aborted <- isAborted (refreshSignal context)
        when (restored && refreshAllowNetwork context && not aborted) $ do
          fetched <- fetchModels context
          abortedAfter <- isAborted (refreshSignal context)
          unless abortedAfter $ do
            now <- nowMillis
            let entry = ModelsStoreEntry {entryModels = fetched, entryLastModified = Nothing, entryCheckedAt = Just now, entryEtag = Nothing}
            _ <- refreshPublish context (ModelsPublication (Just (Just entry)) (Just (setDynamicModels fetched)))
            pure ()
      images = cpImages input
      classifiers = cpClassifiers input
  pure
    Provider
      { providerId = cpId input
      , providerName = maybe (cpId input) id (cpName input)
      , providerBaseUrl = cpBaseUrl input
      , providerHeaders = cpHeaders input
      , providerAuth = cpAuth input
      , providerAllModels = readIORef current
      , providerRefreshModels = refresh <$> cpFetchModels input
      , providerRefreshModelsAuth = RefreshWithCredential
      , providerFilterModels = cpFilterModels input
      , providerFilterAllModels = cpFilterAllModels input
      , providerChat = cpChat input
      , providerFetchDeferred = if anyChatApi (isJust . chatFetchDeferred) (cpChat input) then Just (deferredFetcher (cpId input) (cpChat input)) else Nothing
      , providerCancelDeferred = if anyChatApi (isJust . chatCancelDeferred) (cpChat input) then Just (deferredCanceller (cpId input) (cpChat input)) else Nothing
      , providerGenerateImages =
          if Map.null images
            then Nothing
            else Just . ImagesApi $ \model context options -> case Map.lookup (imageApiText (imgApi model)) images of
              Just implementation -> generateImagesWith implementation model context options
              Nothing -> imageErrorResult model ResultError ("Provider " <> cpId input <> " has no image generation implementation for \"" <> imageApiText (imgApi model) <> "\"")
      , providerClassify =
          if Map.null classifiers
            then Nothing
            else Just . ClassifierApi' $ \model context options -> case Map.lookup (classifierApiText (clfApi model)) classifiers of
              Just implementation -> classifyWith implementation model context options
              Nothing -> classifierErrorResult model ResultError ("Provider " <> cpId input <> " has no classifier implementation for \"" <> classifierApiText (clfApi model) <> "\"")
      }

-- 聊天实现里是否有某个 API 满足条件：已知 API 的表与按名字登记的自定义 API 都算。
anyChatApi :: (forall api. ChatApi api -> Bool) -> ChatImpl -> Bool
anyChatApi test = \case
  NoChat -> False
  UniversalChat universal -> test (universal :: ChatApi 'CustomApi)
  ChatByApi table customs -> any (\(SomeChatApi _ entry) -> test entry) table || any test (Map.elems customs)

-- 动态模型按（类型，id）覆盖基线；新的放在末尾。
overlayModels :: [AnyModel] -> [AnyModel] -> [AnyModel]
overlayModels baseline dynamic =
  let dynamicByKey = Map.fromList [(modelTypeKey model, model) | model <- dynamic]
      baselineKeys = Map.fromList [(modelTypeKey model, ()) | model <- baseline]
      replaced = [maybe model id (Map.lookup (modelTypeKey model) dynamicByKey) | model <- baseline]
      added = [model | model <- dynamic, not (Map.member (modelTypeKey model) baselineKeys)]
   in replaced ++ dedupe added
  where
    dedupe = go Map.empty
    go _ [] = []
    go seen (model : rest)
      | Map.member (modelTypeKey model) seen = go seen rest
      | otherwise = model : go (Map.insert (modelTypeKey model) () seen) rest

-- 取回延迟响应：按模型的 API 找实现。
deferredFetcher :: Text -> ChatImpl -> DeferredFetcher
deferredFetcher provider impl = DeferredFetcher $ \model deferredHandle options ->
  case lookupChatApi impl model >>= chatFetchDeferred of
    Just fetch -> fetch model deferredHandle options
    Nothing ->
      failedStream model (modelsError ErrProvider ("Provider " <> provider <> " does not support deferred responses for \"" <> modelApiText model <> "\""))

-- 取消延迟响应：按模型的 API 找实现。
deferredCanceller :: Text -> ChatImpl -> DeferredCanceller
deferredCanceller provider impl = DeferredCanceller $ \model deferredHandle options ->
  case lookupChatApi impl model >>= chatCancelDeferred of
    Just cancel -> cancel model deferredHandle options
    Nothing -> throwIO (modelsError ErrProvider ("Provider " <> provider <> " cannot cancel deferred responses for \"" <> modelApiText model <> "\""))

-- 一个立刻以准备阶段错误结束的流。
failedStream :: Model api -> ModelsError -> IO (EventStream 'Pending)
failedStream model err =
  streamWith (modelApiText model) (modelProviderOf model) (modelIdOf model) (\_ -> throwIO err)
