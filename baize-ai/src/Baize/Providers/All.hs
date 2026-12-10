-- 全部内置提供商，对应上游 providers/all.ts。
module Baize.Providers.All
  ( builtinProviders
  , registerBuiltinProviders
  , builtinModels
  , googleAiUltraProvider
  , GoogleAiUltraClient (..)
  , radiusProvider
  , RadiusProviderOptions (..)
  , defaultRadiusProviderOptions
  , module Baize.Catalog
  ) where

import Baize.Catalog
import Baize.Errors (ModelsErrorCode (..), modelsError)
import Baize.Models (CreateModelsOptions, Models, createModels, setProvider)
import Baize.Provider (Provider)
import Baize.Providers.AmazonBedrock (amazonBedrockProvider)
import Baize.Providers.AntLing (antLingProvider)
import Baize.Providers.Anthropic (anthropicProvider)
import Baize.Providers.Azure (azureProvider)
import Baize.Providers.Baseten (basetenProvider)
import Baize.Providers.Cerebras (cerebrasProvider)
import Baize.Providers.CloudflareAIGateway (cloudflareAIGatewayProvider)
import Baize.Providers.CloudflareWorkersAI (cloudflareWorkersAIProvider)
import Baize.Providers.DeepSeek (deepseekProvider)
import Baize.Providers.Fireworks (fireworksProvider)
import Baize.Providers.GithubCopilot (githubCopilotProvider)
import Baize.Providers.Google (googleProvider)
import Baize.Providers.GoogleAiUltra (GoogleAiUltraClient (..), googleAiUltraProvider)
import Baize.Providers.GoogleVertex (googleVertexProvider)
import Baize.Providers.Groq (groqProvider)
import Baize.Providers.HuggingFace (huggingfaceProvider)
import Baize.Providers.KimiCoding (kimiCodingProvider)
import Baize.Providers.Meta (metaProvider)
import Baize.Providers.MiniMax (minimaxProvider)
import Baize.Providers.MiniMaxCn (minimaxCnProvider)
import Baize.Providers.Mistral (mistralProvider)
import Baize.Providers.MoonshotAI (moonshotaiProvider)
import Baize.Providers.MoonshotAICn (moonshotaiCnProvider)
import Baize.Providers.Nvidia (nvidiaProvider)
import Baize.Providers.OpenAI (openaiProvider)
import Baize.Providers.OpenAICodex (openaiCodexProvider)
import Baize.Providers.OpenCode (opencodeProvider)
import Baize.Providers.OpenCodeGo (opencodeGoProvider)
import Baize.Providers.OpenRouter (openrouterProvider)
import Baize.Providers.QwenTokenPlan (qwenTokenPlanProvider)
import Baize.Providers.QwenTokenPlanCn (qwenTokenPlanCnProvider)
import Baize.Providers.QwenTokenPlanIndividual (qwenTokenPlanIndividualProvider)
import Baize.Providers.QwenTokenPlanIndividualCn (qwenTokenPlanIndividualCnProvider)
import Baize.Providers.Radius (RadiusProviderOptions (..), defaultRadiusProviderOptions, radiusProvider)
import Baize.Providers.Together (togetherProvider)
import Baize.Providers.Typesafe (typesafeProvider)
import Baize.Providers.VercelAIGateway (vercelAIGatewayProvider)
import Baize.Providers.XAI (xaiProvider)
import Baize.Providers.Xiaomi (xiaomiProvider)
import Baize.Providers.XiaomiTokenPlanAms (xiaomiTokenPlanAmsProvider)
import Baize.Providers.XiaomiTokenPlanCn (xiaomiTokenPlanCnProvider)
import Baize.Providers.XiaomiTokenPlanSgp (xiaomiTokenPlanSgpProvider)
import Baize.Providers.Zai (zaiProvider)
import Baize.Providers.ZaiCodingCn (zaiCodingCnProvider)
import Control.Exception (throwIO)
import qualified Data.Text as T

-- | 新建的全部内置提供商，google-ai-ultra 除外：它需要应用自己的 Google 客户端（见『googleAiUltraProvider』）。
-- 嵌入的目录解码失败时抛出 ModelsError model_source，而不是给出没有模型的提供商。
builtinProviders :: IO [Provider]
builtinProviders = case decodeBuiltinCatalog of
  Left err -> throwIO (modelsError ErrModelSource ("Built-in model catalog is invalid: " <> T.pack err))
  Right _ ->
    sequence
      [ amazonBedrockProvider
      , antLingProvider
      , anthropicProvider
      , azureProvider
      , basetenProvider
      , cerebrasProvider
      , cloudflareAIGatewayProvider
      , cloudflareWorkersAIProvider
      , deepseekProvider
      , fireworksProvider
      , githubCopilotProvider
      , googleProvider
      , googleVertexProvider
      , groqProvider
      , huggingfaceProvider
      , kimiCodingProvider
      , metaProvider
      , minimaxProvider
      , minimaxCnProvider
      , mistralProvider
      , moonshotaiProvider
      , moonshotaiCnProvider
      , nvidiaProvider
      , openaiProvider
      , openaiCodexProvider
      , opencodeProvider
      , opencodeGoProvider
      , openrouterProvider
      , qwenTokenPlanProvider
      , qwenTokenPlanCnProvider
      , qwenTokenPlanIndividualProvider
      , qwenTokenPlanIndividualCnProvider
      , radiusProvider defaultRadiusProviderOptions
      , togetherProvider
      , typesafeProvider
      , vercelAIGatewayProvider
      , xaiProvider
      , xiaomiProvider
      , xiaomiTokenPlanAmsProvider
      , xiaomiTokenPlanCnProvider
      , xiaomiTokenPlanSgpProvider
      , zaiProvider
      , zaiCodingCnProvider
      ]

-- | 把全部内置提供商登记进一个集合。
registerBuiltinProviders :: Models -> IO ()
registerBuiltinProviders models = builtinProviders >>= mapM_ (setProvider models)

-- | 登记了全部内置提供商的新集合。
builtinModels :: CreateModelsOptions -> IO Models
builtinModels options = do
  models <- createModels options
  registerBuiltinProviders models
  pure models
