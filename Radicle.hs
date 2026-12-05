{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}

module Radicle where

import Base (OS)
import Caddy (CaddyConfiguration (..), caddyServiceConfiguredFor, caddySiteConfigured)
import qualified Data.List as List
import Data.String (IsString)
import Propellor
import Propellor.Base (
  asks,
  combineModes,
  doesDirectoryExist,
  doesFileExist,
  liftIO,
  readProcess,
  removeDirectoryRecursive,
  takeDirectory,
  withPrivData,
  (<.>),
  (</>),
 )
import qualified Propellor.Property.File as File
import qualified Propellor.Property.Systemd as Systemd
import qualified Propellor.Property.User as User
import Rust (crateInstalled, rustInstalled)
import System.Posix.Files (groupModes, otherExecuteMode, otherReadMode, ownerModes)

radiclePackage :: Package
radiclePackage =
  Package "radicle" radicleKey radicleUrl radicleSigUrl radicleSHA256Url radicleVersion
 where
  radicleVersion = "1.9.1"
  radicleKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIL460KIEccS4881p7PPpiiQBsxF+H5tgC6De6crw9rbU"
  radicleUrl =
    "https://files.radicle.dev/releases/"
      <> radicleVersion
      <> "/radicle-"
      <> radicleVersion
      <> "-x86_64-unknown-linux-musl.tar.xz"
  radicleSigUrl =
    "https://files.radicle.dev/releases/"
      <> radicleVersion
      <> "/radicle-"
      <> radicleVersion
      <> "-x86_64-unknown-linux-musl.tar.xz.sig"
  radicleSHA256Url =
    "https://files.radicle.dev/releases/"
      <> radicleVersion
      <> "/radicle-"
      <> radicleVersion
      <> "-x86_64-unknown-linux-musl.tar.xz.sha256"

radicleHttpPackage :: Package
radicleHttpPackage =
  Package "radicle-http" radicleHttpKey radicleHttpUrl radicleHttpSigUrl radicleHttpSHA256Url radicleHttpVersion
 where
  radicleHttpVersion = "0.31.0"
  radicleHttpKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIKU7IHRsae2q1/qd8NaWxfGhPEFGHwK1dcxvSjNdttjb"
  radicleHttpUrl =
    "https://files.radicle.dev/releases/radicle-httpd/"
      <> radicleHttpVersion
      <> "/radicle-httpd-"
      <> radicleHttpVersion
      <> "-x86_64-unknown-linux-musl.tar.xz"
  radicleHttpSigUrl =
    "https://files.radicle.dev/releases/radicle-httpd/"
      <> radicleHttpVersion
      <> "/radicle-httpd-"
      <> radicleHttpVersion
      <> "-x86_64-unknown-linux-musl.tar.xz.sig"
  radicleHttpSHA256Url =
    "https://files.radicle.dev/releases/radicle-httpd/"
      <> radicleHttpVersion
      <> "/radicle-httpd-"
      <> radicleHttpVersion
      <> "-x86_64-unknown-linux-musl.tar.xz.sha256"

newtype NID = NID {unnid :: String}
  deriving newtype (Eq, Show, Read, IsString)

newtype RID = RID {unrid :: String}
  deriving newtype (Eq, Show, Read, IsString)

-- From https://app.radicle.dev/nodes/radicle.liw.fi/rad%3AzwTxygwuz5LDGBq255RA2CbNGrz8/tree/doc/userguide.md
radicleCIInstalled :: User -> String -> [NID] -> [RID] -> RevertableProperty OS OS
radicleCIInstalled user@(User userName) hostname authorizedNodes authorizedRepos = setupRadicleCI <!> teardownRadicleCI
 where
  group = Group userName

  setupRadicleCI =
    propertyList "Radicle CI installed" $
      props
        & crateInstalled user ["radicle-ci-broker", "radicle-native-ci"]
          `requires` rustInstalled user
          `requires` radicleInstalledFor user
        & ciConfigured
        & Systemd.enabled "radicle-ci"
        & Systemd.restarted "radicle-ci"

  teardownRadicleCI =
    tightenTargets $
      propertyList "Radicle CI removed" $
        props
          ! crateInstalled user ["radicle-ci-broker", "radicle-native-ci"]

  ciConfigured :: Property OS
  ciConfigured =
    withPrivData (PrivFile "radicle-pwd") hostContext $ \getPrivDataPwd ->
      property' ("radicle CI configured for " <> userName) $ \w -> do
        getPrivDataPwd $ \(PrivData radiclePwd) -> do
          dir <- liftIO $ User.homedir user
          ensureProperty w $
            ( File.hasContent (configFilePath dir) (configFile dir)
                <> File.ownerGroup (configFilePath dir) user group
                <> File.hasContent (nativeConfigFilePath dir) (nativeConfigFile dir)
                <> File.ownerGroup (nativeConfigFilePath dir) user group
                <> File.hasContent "/etc/systemd/system/radicle-ci.service" (ciService dir radiclePwd)
            )
              `requires` File.ownerGroup (cacheDir dir) user group
              `requires` File.dirExists (cacheDir dir)
              `requires` File.ownerGroup (configDir dir) user group
              `requires` File.dirExists (configDir dir)
              `requires` File.ownerGroup stateDir user group
              `requires` File.mode stateDir (combineModes [ownerModes, groupModes, otherReadMode, otherExecuteMode])
              `requires` File.dirExists stateDir

  cacheDir dir = dir </> ".cache" </> "radicle"

  binDir dir = dir </> ".cargo" </> "bin"

  configDir dir = dir </> ".config" </> "radicle"

  configFilePath dir = configDir dir </> "ci-broker.yaml"

  nativeConfigFilePath dir = configDir dir </> "native-ci.yaml"

  stateDir = "/var/www" </> hostname </> "public_html/state"

  nativeConfigFile dir =
    [ "base_url: https://" <> hostname </> "state"
    , "state: " <> stateDir
    , "log: " <> cacheDir dir </> "native-ci.log"
    ]

  configFile dir =
    [ "db: " <> cacheDir dir </> "ci-broker.db"
    , "report_dir: " <> stateDir
    , "default_adapter: native"
    , "queue_len_interval: 1min"
    , "adapters:"
    , "  native:"
    , "    command: " <> binDir dir </> "radicle-native-ci"
    , "    env:"
    , "      RADICLE_NATIVE_CI: " <> nativeConfigFilePath dir
    , "triggers:"
    , "  - adapter: native"
    , "    filters:"
    , "    - !And"
    , "      - !Or"
    ]
      <> map (\nid -> "        - !Node " <> show nid) authorizedNodes
      <> ["      - !Or"]
      <> map (\rid -> "        - !Repository " <> show rid) authorizedRepos
      <> [ "      - !HasFile \".radicle/native.yaml\""
         , "      - !Or"
         , "        - !BranchUpdated"
         , "        - !DefaultBranch"
         , "        - !PatchCreated"
         , "        - !PatchUpdated"
         ]

  ciService dir radiclePwd =
    [ "[Unit]"
    , "Description=Radicle CI"
    , "After=network.target network-online.target"
    , "Requires=network-online.target"
    , ""
    , "[Service]"
    , "User=" <> userName
    , "Group=" <> userName
    , "Environment=RAD_PASSPHRASE=\"" <> radiclePwd <> "\""
    , "ExecStart= " <> binDir dir </> "cib" <> " --config " <> configFilePath dir <> " process-events"
    , "KillMode=process"
    , "Restart=always"
    , "RestartSec=3"
    , ""
    , "[Install]"
    , "WantedBy=multi-user.target"
    ]

radicleSeedInstalled :: String -> RevertableProperty OS OS
radicleSeedInstalled userName =
  setupRadicleSeed <!> teardownRadicleSeed
 where
  home = "/home" </> userName
  group = Group userName
  user = User userName

  usrLocal = "/usr/local"
  radicleDir = home </> ".radicle"
  archivePath name = "/tmp" </> name <.> "tar.xz"

  setupRadicleSeed =
    tightenTargets $
      propertyList "Radicle seed installed" $
        props
          & User.accountFor user
          & User.systemGroup group
          & User.hasGroup user group
          & File.dirExists radicleDir
          & File.ownerGroup radicleDir user group
          & downloadAndInstall
            user
            group
            usrLocal
            (archivePath "radicle")
            radiclePackage
          & downloadAndInstall
            user
            group
            usrLocal
            (archivePath "radicle-http")
            radicleHttpPackage
          & authenticateRadicle user "/usr/local"
          & serviceConfigured user
          & Systemd.enabled "radicle-node"
          & Systemd.restarted "radicle-node"
          & seeding user "/usr/local" seeds
          & httpServiceConfigured user

  teardownRadicleSeed =
    tightenTargets $
      propertyList "Radicle seed removed" $
        props
          & check
            (doesFileExist "/etc/systemd/system/radicle-node.service")
            (Systemd.disabled "radicle-node" `requires` Systemd.stopped "radicle-node")
          & File.notPresent "/etc/systemd/system/radicle-node.service"
          & User.nuked user User.YesReallyDeleteHome

  seeds =
    [ SeedFollowed "rad:z3DHQu16u3Do8Da4WMytx36qdanz5" ["z6MkgrwQNecpatYWTPnzvZfWt6jpxZq1zK7zuz8QmndpMrGJ"]
    , SeedAll "rad:z3gqcJUoA1n9HaHKufZs5FCSGazv5" []
    , SeedAll "rad:z28SSH7hyCTu387guFhtPXYxcwtUs" []
    , SeedAll "rad:z2o8qEBu3CSM4bkNeZYnHe1E95Rkk" []
    , SeedAll "rad:z3dJN5wKp9HLZzKgCvygHwWaJUjtF" []
    , SeedAll "rad:z3PQYrvBT8B2zP3XdGoXdUd2Enftc" []
    , SeedAll "rad:z3DHQu16u3Do8Da4WMytx36qdanz5" []
    , SeedAll "rad:zkw8cuTp2YRsk1U68HJ9sigHYsTu" []
    , SeedAll "rad:z3wx8j3x5bcvAYDJB62zKGM5Y69mM" []
    , SeedAll "rad:zpZ4szHxvnyVyDiy2acfcVEzxza9" []
    , SeedAll "rad:z2a7Te5b28CX5YyPQ7ihrdG2EEUsC" []
    , SeedAll "rad:zb49c8nFwypXku4HnjE2qboXJS9J" []
    , SeedAll "rad:z3y2dFTGkMKCgNqYnQt1V9FYrd7eX" []
    , SeedAll "rad:z4QBQYzMP9DtUJmejVyDHkCyTVj8G" []
    , SeedAll "rad:z3RocmVufT6ZBUxLSCG6CPzvzP3qX" []
    , SeedAll "rad:z2FyzwG7nnZnZm6cnRuDdkUTGBvd5" []
    , SeedAll "rad:z4G3FVTQJChcbGMAUQkSeR5yyuzor" []
    , SeedAll "rad:z2o7yJKSodNLjtqDfna8LPDhx4Shg" []
    , SeedAll "rad:z2TVj3gRjRcaVGu3Rxf6viRDwzvQn" []
    , SeedAll "rad:z43MuaHvu2aQBXNT2rRZZWwW4nooq" ["z6MkhgPg6WShnhJcmfwox4G5yL3EvJ2zW8L31SZLD95yUi11"]
    , SeedAll "rad:z3mEwM9vyHQn67j3sYdg7hgHXDJ3X" []
    , SeedAll "rad:z3RkvuMJdX4uY1Sk2AegLZXHwhDgD" []
    , SeedAll "rad:z3HkJisy8bCtTZqhWLD6zTtxUkYVW" []
    , SeedAll "rad:z26Q59PxzzVuQE3CihddLq1PZJQqU" []
    , SeedAll "rad:zdkPMhEkSkK7dwQuoLgS1CQ4CAqw" []
    , SeedAll "rad:z2WXmoGCTkZ4UauYjFJjcTfJQuEvE" []
    ]

data Seed
  = SeedAll
      { repo :: String
      , from :: [String]
      }
  | SeedFollowed
      { repo :: String
      , from :: [String]
      }

seeding :: User -> FilePath -> [Seed] -> Property OS
seeding user radicleDir seeds =
  withPrivData (PrivFile "radicle-pwd") hostContext $ \getPrivDataPwd ->
    property' "radicle node service file" $ \w ->
      getPrivDataPwd $ \(PrivData privDataPwd) ->
        ensureProperty w $
          mconcat (map (seeded privDataPwd) seeds)
 where
  seeded pwd seed =
    userScriptPropertyPty
      user
      [ "export RAD_PASSPHRASE=\"" <> pwd <> "\""
      , radicleDir </> "bin" </> "rad seed " <> repo seed <> " --no-fetch --scope " <> scope seed <> concatMap (" --from " <>) (from seed)
      ]
      `assume` NoChange

  scope = \case
    SeedAll{} -> "all"
    SeedFollowed{} -> "followed"

serviceConfigured :: User -> Property OS
serviceConfigured user@(User userName) =
  propertyList "Radicle node configured" $
    props
      & configFileForNode user configFile
      & serviceFileForNode
 where
  serviceFileForNode :: Property OS
  serviceFileForNode =
    withPrivData (PrivFile "radicle-pwd") hostContext $ \getPrivDataPwd ->
      property' "radicle node service file" $ \w ->
        getPrivDataPwd $ \(PrivData privDataPwd) ->
          ensureProperty w $
            File.hasContent "/etc/systemd/system/radicle-node.service" (nodeService privDataPwd)

  -- TODO: should not be hardcoded but deduced from Tor service output?
  onionAddress = "tk7hobv7lpe6axiq6wlkarevp3dsnzvo7s6wuefloe7shbsvnkpm75yd.onion:8776"

  -- TODO: add pinned repositories
  -- TODO: make a model for the node config that can be rendered to JSON
  configFile host =
    [ "{"
    , "  \"node\": {"
    , "    \"alias\": \"" <> userName <.> host <> "\","
    , "    \"externalAddresses\": [\"" <> host <> ":8776\", \"" <> onionAddress <> "\"],"
    , "    \"onion\": {"
    , "        \"mode\": \"proxy\","
    , "        \"address\": \"127.0.0.1:9050\""
    , "    },"
    , "    \"seedingPolicy\": {"
    , "      \"default\": \"block\""
    , "    }"
    , "  }"
    , "}"
    ]

  nodeService radiclePwd =
    [ "[Unit]"
    , "Description=Radicle Node"
    , "After=network.target network-online.target"
    , "Requires=network-online.target"
    , ""
    , "[Service]"
    , "User=" <> userName
    , "Group=" <> userName
    , "ExecStart=/usr/local/bin/radicle-node --listen 0.0.0.0:8776 --force --log-logger systemd --log-level debug"
    , "Environment=RAD_HOME=/home/" <> userName </> ".radicle RUST_BACKTRACE=1 RUST_LOG=info RAD_PASSPHRASE=\"" <> radiclePwd <> "\""
    , "KillMode=process"
    , "Restart=always"
    , "RestartSec=3"
    , ""
    , "[Install]"
    , "WantedBy=multi-user.target"
    ]

httpServiceConfigured :: User -> Property OS
httpServiceConfigured user@(User userName) =
  tightenTargets $
    propertyList "HTTP radicle service configured" $
      props
        & File.hasContent "/etc/systemd/system/radicle-http.service" httpService
        & Systemd.enabled "radicle-http"
        & Systemd.restarted "radicle-http"
        & caddyServiceConfiguredFor user
        & caddySiteConfigured "seed.hydra.bzh" (ReverseProxy "127.0.0.1" 8080 []) Nothing
 where
  httpService =
    [ "[Unit]"
    , "Description=Radicle HTTP Daemon"
    , "After=network.target network-online.target"
    , "Requires=network-online.target"
    , ""
    , "[Service]"
    , "User=" <> userName
    , "Group=" <> userName
    , "ExecStart=/usr/local/bin/radicle-httpd --listen 127.0.0.1:8080"
    , "Environment=RAD_HOME=/home/" <> userName <> "/.radicle RUST_BACKTRACE=1 RUST_LOG=info"
    , "KillMode=process"
    , "Restart=always"
    , "RestartSec=1"
    , ""
    , "[Install]"
    , "WantedBy=multi-user.target"
    ]

configFileForNode :: User -> (String -> [String]) -> Property OS
configFileForNode user@(User userName) configuration =
  property' "radicle node config file" $ \w -> do
    dir <- liftIO $ User.homedir user
    host <- asks hostName
    ensureProperty w $
      ( File.hasContent (configFilePath dir) (configuration host)
          <> File.ownerGroup (configFilePath dir) user group
      )
 where
  group = Group userName

  configFilePath dir = dir </> ".radicle" </> "config.json"

radicleInstalledFor :: User -> RevertableProperty OS OS
radicleInstalledFor user@(User userName) =
  setupRadicle <!> teardownRadicle
 where
  setupRadicle =
    propertyList "Radicle installed" $
      props
        & File.dirExists radicleDir
        & File.ownerGroup radicleDir user group
        & downloadAndInstall
          user
          group
          radicleDir
          (archivePath "radicle")
          radiclePackage
        & authenticateRadicle user radicleDir
        & configFileForNode user configFile
        & nodeRunning user (radicleDir </> "bin" </> "rad")

  teardownRadicle =
    tightenTargets $
      propertyList "Radicle removed" $
        props
          & nodeStopped
          & dirNotPresent radicleDir

  nodeStopped :: Property OS
  nodeStopped =
    withPrivData (PrivFile "radicle-pwd") hostContext $ \getPrivDataPwd ->
      property' "radicle node stopped" $ \w -> do
        getPrivDataPwd $ \(PrivData privDataPwd) ->
          ensureProperty
            w
            ( userScriptPropertyPty
                user
                [ "export RAD_PASSPHRASE=\"" <> privDataPwd <> "\""
                , radicleDir </> "bin" </> "rad node stop"
                ]
                `assume` NoChange
            )

  -- FIXME: should not be hardcoded
  home = "/home" </> userName
  group = Group userName

  radicleDir = home </> ".radicle"
  archivePath name = home </> name <.> "tar.xz"

  configFile host =
    [ "{"
    , "  \"publicExplorer\": \"https://app.radicle.dev/nodes/$host/$rid$path\","
    , "  \"preferredSeeds\": ["
    , "    \"z6MkrLMMsiPWUcNPHcRajuMi9mDfYckSoJyPwwnknocNYPm7@iris.radicle.network:8776\","
    , "    \"z6Mkmqogy2qEM2ummccUthFEaaHvyYmYBYh3dbe9W4ebScxo@rosa.radicle.network:8776\","
    , "    \"z6MkuyPDChcwCruKGd2tw54FZo2HemY135JvTLzbVTvoWKJR@index.radicle.garden:8776\","
    , "    \"z6MkfiRENtzUJiU1kxLhxWMWFCiGGxGi6jEbj33Pq9zBVQkK@cardano.hydra.bzh:8776\""
    , "  ],"
    , "  \"web\": {"
    , "    \"pinned\": {"
    , "      \"repositories\": []"
    , "    }"
    , "  },"
    , "  \"cli\": {"
    , "    \"hints\": true"
    , "  },"
    , "  \"node\": {"
    , "    \"alias\": \"" <> userName <.> host <> "\","
    , "    \"listen\": [\"0.0.0.0:8776\"],"
    , "    \"onion\": {"
    , "        \"mode\": \"proxy\","
    , "        \"address\": \"127.0.0.1:9050\""
    , "    },"
    , "    \"peers\": {"
    , "      \"type\": \"dynamic\""
    , "    },"
    , "    \"connect\": [],"
    , "    \"externalAddresses\": [],"
    , "    \"network\": \"main\","
    , "    \"log\": \"INFO\","
    , "    \"relay\": \"auto\","
    , "    \"limits\": {"
    , "      \"routingMaxSize\": 1000,"
    , "      \"routingMaxAge\": 604800,"
    , "      \"gossipMaxAge\": 1209600,"
    , "      \"fetchConcurrency\": 1,"
    , "      \"maxOpenFiles\": 4096,"
    , "      \"rate\": {"
    , "        \"inbound\": {"
    , "          \"fillRate\": 5.0,"
    , "          \"capacity\": 1024"
    , "        },"
    , "        \"outbound\": {"
    , "          \"fillRate\": 10.0,"
    , "          \"capacity\": 2048"
    , "        }"
    , "      },"
    , "      \"connection\": {"
    , "        \"inbound\": 128,"
    , "        \"outbound\": 16"
    , "      }"
    , "    },"
    , "    \"workers\": 8,"
    , "    \"seedingPolicy\": {"
    , "      \"default\": \"block\""
    , "    }"
    , "  }"
    , "}"
    ]

downloadAndInstall ::
  User ->
  Group ->
  FilePath ->
  FilePath ->
  Package ->
  Property OS
downloadAndInstall user group installDir archive Package{name, url, sha256Url, version} =
  tightenTargets $
    check (shouldUnpack (installDir </> name) version) $
      propertyList ("Download and install " <> name) $
        props
          & check
            (shouldDownload sha256Url archive)
            ( cmdProperty
                "curl"
                ["-o", archive, "-L", url]
                `changesFileContent` archive
            )
            `describe` ( "Archive for "
                           <> name
                           <> " downloaded from "
                           <> url
                       )
          & ( cmdProperty
                "tar"
                ["--strip-components", "1", "-C", installDir, "-xf", archive]
                `changesFileContent` (installDir </> name)
            )
            `describe` ("Radicle " <> version <> " unpacked")

shouldDownload :: String -> FilePath -> IO Bool
shouldDownload sha256Url archive = do
  sha256 <- head . words . head . lines <$> readProcess "curl" ["-o", "-", "-L", sha256Url]
  hasFile <- doesFileExist archive
  if not hasFile
    then pure True
    else (/= sha256) . head . words . head . lines <$> readProcess "/usr/bin/sha256sum" [archive]

shouldUnpack :: FilePath -> String -> IO Bool
shouldUnpack exe radicleVersion = do
  hasFile <- doesFileExist exe
  if hasFile
    then
      not
        . (radicleVersion `elem`)
        . words
        . head
        . lines
        <$> readProcess exe ["--version"]
    else pure True

nodeRunning :: User -> FilePath -> Property OS
nodeRunning user radExe =
  withPrivData (PrivFile "radicle-pwd") hostContext $ \getPrivDataPwd ->
    property' ("radicle node " <> radExe <> " running") $ \w -> do
      getPrivDataPwd $ \(PrivData privDataPwd) ->
        ensureProperty
          w
          ( userScriptPropertyPty
              user
              [ "export RAD_PASSPHRASE=\"" <> privDataPwd <> "\""
              , radExe <> " node start --path " <> radicleNodePath
              ]
              `assume` NoChange
          )
 where
  radicleNodePath = takeDirectory radExe </> "radicle-node"

authenticateRadicle :: User -> FilePath -> Property OS
authenticateRadicle user@(User userName) exePath =
  withPrivData (PrivFile "radicle-seed") hostContext $ \getPrivDataSeed ->
    withPrivData (PrivFile "radicle-pwd") hostContext $ \getPrivDataPwd ->
      property' "radicle configured" $ \w -> do
        host <- asks hostName
        getPrivDataSeed $ \(PrivData privDataSeed) ->
          getPrivDataPwd $ \(PrivData privDataPwd) -> do
            ensureProperty
              w
              (radAuth exePath user (userName <.> host) privDataSeed privDataPwd)

radAuth :: FilePath -> User -> String -> String -> String -> Property UnixLike
radAuth exePath user nodeName privDataSeed privDataPwd =
  check (not <$> keysExist) $
    userScriptPropertyPty
      user
      [ "export RAD_KEYGEN_SEED=\"" <> privDataSeed <> "\""
      , "export RAD_PASSPHRASE=\"" <> privDataPwd <> "\""
      , exePath </> "bin" </> "rad auth --alias " <> nodeName
      ]
 where
  keysExist = do
    radicleDir <- User.homedir user
    doesFileExist (radicleDir </> "keys/radicle")

data Package = Package
  { name :: String
  , key :: String
  , url :: String
  , sigUrl :: String
  , sha256Url :: String
  , version :: String
  }

-- | Removes a directory, and all its contents.
dirNotPresent :: FilePath -> Property UnixLike
dirNotPresent dir =
  check (doesDirectoryExist dir) $
    property (dir ++ " not present") $
      makeChange $
        removeDirectoryRecursive dir

-- | A property that can satisfied by running a script
-- as user (cd'd to their home directory), allocating a pseudo-terminal.
-- This is important if the commands being run need to interact expect
-- the input to be a terminal.
--
-- NOTE: The `Script`'s lines should not end with a newline.
userScriptPropertyPty :: User -> Script -> UncheckedProperty UnixLike
userScriptPropertyPty (User user) script =
  cmdProperty
    "su"
    ["-P", "--login", "--shell", "/bin/sh", "-c", shellcmd, user]
 where
  shellcmd = List.intercalate " ; " ("set -e" : "cd" : script)

trustedNodes :: [NID]
trustedNodes =
  [ NID "z6MkhgPg6WShnhJcmfwox4G5yL3EvJ2zW8L31SZLD95yUi11"
  , NID "z6MkgrwQNecpatYWTPnzvZfWt6jpxZq1zK7zuz8QmndpMrGJ"
  , NID "z6MknbWpMGohJJxXzJSYP178o573QHgPLsNwvCc5UqGrJFcM"
  ]
