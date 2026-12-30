{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}

-- | Properties for running llama-server as a macOS launchd service.
module Llama where

import Base (OSDarwin)
import Propellor.Base (
  Property,
  User (..),
  combineProperties,
  props,
  requires,
  (&),
  (</>),
 )
import qualified Propellor.Property.Brew as Brew
import Propellor.Property.Darwin (Service (..), running)

data LlamaModel
  = LocalModel FilePath
  | -- | Model will be downloaded if no file is given
    HuggingFaceModel String (Maybe String) -- repo, file
  deriving (Show, Eq)

-- | Configuration for llama-server.
data LlamaConfig = LlamaConfig
  { llamaModel :: LlamaModel
  -- ^ Path to the GGUF model file
  , llamaEmbeddings :: Bool
  -- ^ Whether to expose the embedding endpoint
  , llamaPooling :: PoolingType
  -- ^ Pooling type
  , llamaPort :: Int
  -- ^ Port to listen on
  , llamaHost :: String
  -- ^ Host to listen on
  , llamaContextSize :: Int
  -- ^ Size of prompt context, defaults to model if 0
  , llamaMaxBatchSize :: Int
  -- ^ Physical maximum batch size
  , llamaMaxLayersInVRAM :: Int
  -- ^ Maximum number of layers in VRAM
  , llamaVerbose :: Bool
  -- ^ Maximum logs verbosity
  , llamaMaxSlot :: Int
  -- ^ Maximum number of slots
  -- Each slot can serve in parallel requests  but maintains a KV cache therefore consuming
  -- memory.
  , llamaCacheType :: (CacheType, CacheType)
  -- ^ Cache type quantization
  }
  deriving (Show, Eq)

data CacheType = F32 | F16 | Q8_0 | Q4_0
  deriving (Eq)

instance Show CacheType where
  show = \case
    F32 -> "f32"
    F16 -> "f16"
    Q8_0 -> "q8_0"
    Q4_0 -> "q4_0"

data PoolingType = None | Mean | Cls | Last | Rank
  deriving (Eq)

instance Show PoolingType where
  show = \case
    None -> "none"
    Mean -> "mean"
    Cls -> "cls"
    Last -> "last"
    Rank -> "rank"

-- | Service name for llama-server.
llamaServiceName :: String
llamaServiceName = "com.llama.server"

-- | Build the llama-server command arguments from configuration.
llamaServerArgs :: LlamaConfig -> [String]
llamaServerArgs cfg =
  ["/opt/homebrew/bin/llama-server"]
    ++ ["--port", show (llamaPort cfg)]
    ++ ["--host", llamaHost cfg]
    ++ llamaModelArgs (llamaModel cfg)
    ++ ["--embedding" | llamaEmbeddings cfg]
    ++ ["--pooling", show (llamaPooling cfg)]
    ++ ["-c", show (llamaContextSize cfg)]
    ++ ["-ub", show (llamaMaxBatchSize cfg)]
    ++ ["-ngl", show (llamaMaxLayersInVRAM cfg)]
    ++ ["-np", show (llamaMaxSlot cfg)]
    ++ ["-ctk", show (fst $ llamaCacheType cfg), "-ctv", show (fst $ llamaCacheType cfg)]
    ++ ["-v" | llamaVerbose cfg]
 where
  llamaModelArgs = \case
    LocalModel path -> ["-m", path]
    HuggingFaceModel repo file -> ["-hf", repo] <> maybe [] (\f -> ["--hf-file", f]) file

-- | Create a launchd Service for llama-server.
llamaService :: User -> LlamaConfig -> Service
llamaService (User svcUserName) cfg =
  Service
    { svcName = llamaServiceName
    , svcUserName
    , svcProgram = llamaServerArgs cfg
    , svcWorkingDir = userDir
    , svcStdoutPath = userDir </> "Library" </> "Logs" </> "llama-server.log"
    , svcStderrPath = userDir </> "Library" </> "Logs" </> "llama-server.err"
    , svcEnvironment =
        [ ("HOME", "/Users" </> svcUserName)
        , ("PATH", "/opt/homebrew/bin:/usr/bin:/bin:/usr/sbin:/sbin")
        ]
    , svcThrottleInterval = 30
    }
 where
  userDir = "/Users" </> svcUserName

-- | Ensures llama-server is installed and running as a launchd service.
--
-- Requires llama.cpp to be installed via Homebrew. The service will be
-- configured to start at boot and restart if it crashes.
--
-- Example usage:
--
-- > & Llama.serverRunning LlamaConfig
-- >     { llamaModel = "/Users/shared/models/llama-7b.gguf"
-- >     , llamaEmbeddings = True
-- >     , llamaPort = 8080
-- >     }
serverRunning :: User -> LlamaConfig -> Property OSDarwin
serverRunning user cfg =
  combineProperties ("llama-server running on port " ++ show (llamaPort cfg)) $
    props
      & running (llamaService user cfg)
        `requires` Brew.installed "llama.cpp"
