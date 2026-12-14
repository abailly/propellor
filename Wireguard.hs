{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeOperators #-}

-- | Hub-and-spoke WireGuard VPN.
--
-- One host runs 'serverInstalled' (the hub) and knows every client's public
-- key. Each client ('clientInstalled' on Debian, 'darwinClientInstalled' on
-- macOS) only peers with the hub and routes the whole VPN subnet through it,
-- so clients can reach each other via the hub.
module Wireguard (
  IFace (..),
  WgPublicKey (..),
  WgPeer (..),
  Endpoint (..),
  serverInstalled,
  clientInstalled,
  darwinClientInstalled,
) where

import Base (OS, OSDarwin, OSNoInfo)
import Control.Monad (unless)
import Data.Char (isSpace)
import Data.String (IsString)
import Data.Word (Word16)
import Propellor (
  CommandParam (..),
  PrivData (..),
  PrivDataField (..),
  Property,
  RevertableProperty,
  assume,
  check,
  cmdProperty,
  combineProperties,
  describe,
  ensureProperty,
  hostContext,
  onChange,
  property',
  propertyList,
  props,
  scriptProperty,
  tightenTargets,
  (&),
  (<!>),
 )
import Propellor.Base (
  Result (..),
  boolSystem,
  catchIO,
  getTemporaryDirectory,
  liftIO,
  readProcess,
  removeFile,
  shellEscape,
  withPrivData,
  (</>),
 )
import Propellor.Types (HasInfo, type (+))
import qualified Propellor.Property.Apt as Apt
import qualified Propellor.Property.Brew as Brew
import qualified Propellor.Property.File as File
import qualified Propellor.Property.Systemd as Systemd
import System.IO (hClose, hPutStr, openTempFile)
import System.Posix.Files (ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)

newtype IFace = IFace String
  deriving newtype (Show, Eq, IsString)

newtype WgPublicKey = WgPublicKey String
  deriving newtype (Show, Eq, IsString)

data Endpoint = Endpoint String Word16
  deriving (Show, Eq)

-- | A member of the VPN.
data WgPeer = WgPeer
  { peerName :: String
  -- ^ Informative only, written as a comment in the configuration
  , peerPublicKey :: WgPublicKey
  -- ^ Output of @wg pubkey@ for this peer's private key
  , peerAddress :: String
  -- ^ VPN address of this peer, without prefix length (eg. @10.10.0.4@)
  }
  deriving (Show, Eq)

ifName :: String
ifName = "wg0"

-- | VPN subnet routed through the hub.
vpnSubnet :: String
vpnSubnet = "10.10.0.0/16"

listenPort :: Word16
listenPort = 51820

-- * Server (hub)

-- | Installs the hub, listening on 'listenPort', accepting the given clients
-- and forwarding packets between them.
serverInstalled :: WgPeer -> [WgPeer] -> RevertableProperty OS OS
serverInstalled self clients =
  setupWireguard <!> teardownWireguard
 where
  setupWireguard :: Property OS
  setupWireguard =
    propertyList "Wireguard server installed" $
      props
        & ipForwarding
        & linuxInterfaceConfigured configuration

  configuration privateKey =
    [ "[Interface]"
    , "# " <> peerName self
    , "Address = " <> peerAddress self <> "/16"
    , "PrivateKey = " <> privateKey
    , "ListenPort = " <> show listenPort
    ]
      <> concatMap clientPeer clients

  clientPeer WgPeer{peerName, peerPublicKey = WgPublicKey pubKey, peerAddress}
    -- an invalid key would make wg-quick fail and take the whole VPN down
    | not (validKey pubKey) = ["", "# " <> peerName <> ": no valid public key yet, skipped"]
    | otherwise =
    [ ""
    , "[Peer]"
    , "# " <> peerName
    , "PublicKey = " <> pubKey
    , "AllowedIPs = " <> peerAddress <> "/32"
    ]

  ipForwarding :: Property OS
  ipForwarding =
    tightenTargets $
      File.hasContent "/etc/sysctl.d/90-wireguard.conf" ["net.ipv4.ip_forward = 1"]
        `onChange` (cmdProperty "sysctl" ["--system"] `assume` MadeChange)

  teardownWireguard :: Property OS
  teardownWireguard =
    tightenTargets $
      propertyList "Wireguard removed" $
        props
          & Systemd.disabled service
          & Systemd.stopped service
          & Apt.removed ["wireguard"]

-- | A WireGuard key is 32 bytes, base64-encoded.
validKey :: String -> Bool
validKey k = length k == 44 && last k == '='

-- * Debian client

-- | Installs a client (spoke) connecting to the given hub.
clientInstalled :: String -> WgPeer -> Endpoint -> Property OS
clientInstalled address server serverEndpoint =
  propertyList "Wireguard client installed" $
    props & linuxInterfaceConfigured (clientConfiguration address server serverEndpoint)

service :: String
service = "wg-quick@" <> ifName

-- | Writes the interface configuration (which embeds this host's private key,
-- from @PrivFile "wireguard-key"@) and keeps @wg-quick\@wg0@ enabled and
-- running, restarting it whenever the configuration changes.
linuxInterfaceConfigured :: (String -> [String]) -> Property OS
linuxInterfaceConfigured configuration =
  propertyList ("wireguard interface " <> ifName) $
    props
      & Apt.installed ["wireguard"]
      & configured
      & Systemd.enabled service
      & Systemd.started service
 where
  configured :: Property OS
  configured =
    withPrivData (PrivFile "wireguard-key") hostContext $ \getPrivData ->
      property' ("wireguard " <> ifName <> " configured") $ \w ->
        getPrivData $ \(PrivData rawKey) -> let privateKey = trim rawKey in
          ensureProperty w $
            (tightenTargets (File.hasContentProtected confFile (configuration privateKey)) :: Property OSNoInfo)
              `onChange` (tightenTargets (Systemd.restarted service) :: Property OSNoInfo)

confFile :: FilePath
confFile = "/etc/wireguard" </> ifName <> ".conf"

-- | Configuration shared by Debian and macOS clients.
clientConfiguration :: String -> WgPeer -> Endpoint -> String -> [String]
clientConfiguration address server (Endpoint host port) privateKey =
  [ "[Interface]"
  , "Address = " <> address <> "/16"
  , "PrivateKey = " <> privateKey
  , ""
  , "[Peer]"
  , "# " <> peerName server
  , "PublicKey = " <> pubKey
  , "AllowedIPs = " <> vpnSubnet
  , "Endpoint = " <> host <> ":" <> show port
  , -- clients are typically behind NAT: keep the mapping open so that the
    -- hub (and other clients through it) can reach us
    "PersistentKeepalive = 25"
  ]
 where
  WgPublicKey pubKey = peerPublicKey server

-- * macOS client

-- | Installs a client (spoke) on macOS, using Homebrew's @wireguard-tools@
-- (userspace @wireguard-go@) and a one-shot launchd daemon bringing the
-- interface up at boot.
--
-- Propellor runs as a regular user on Darwin, so root operations go through
-- @sudo@ (which must not prompt for a password).
--
-- Note: on macOS the actual interface is named @utunN@; @wg0@ is the name
-- of the configuration, used with @wg-quick@ and @wg show wg0@.
darwinClientInstalled :: String -> WgPeer -> Endpoint -> Property (HasInfo + OSDarwin)
darwinClientInstalled address server serverEndpoint =
  -- combineProperties stops at the first failure: there is no point in
  -- configuring and starting anything if wireguard-tools could not be
  -- installed (a daemon started without wg-quick fails and is not retried)
  combineProperties "Wireguard client installed (macOS)" $
    props
      & Brew.installed "wireguard-tools"
      & configured
      & launchdInstalled
      & interfaceUp
 where
  configured :: Property (HasInfo + OSDarwin)
  configured =
    withPrivData (PrivFile "wireguard-key") hostContext $ \getPrivData ->
      property' ("wireguard " <> ifName <> " configured") $ \w ->
        getPrivData $ \(PrivData rawKey) -> let privateKey = trim rawKey in do
          let content = unlines (clientConfiguration address server serverEndpoint privateKey)
          current <- liftIO $ sudoReadFile confFile
          if current == Just content
            then pure NoChange
            else do
              liftIO $ sudoInstall "700" "/etc/wireguard" Nothing
              liftIO $ sudoInstall "600" confFile (Just content)
              ensureProperty w restartInterface

  restartInterface :: Property OSDarwin
  restartInterface =
    tightenTargets $
      scriptProperty
        [ "sudo " <> wgQuick <> " down " <> ifName <> " 2>/dev/null || true"
        , "sudo " <> wgQuick <> " up " <> ifName
        ]
        `assume` MadeChange

  launchdInstalled :: Property OSDarwin
  launchdInstalled =
    propertyList ("launchd " <> launchdLabel) $
      props
        & check plistNeedsUpdate installPlist
        & check (not <$> isLoaded) loadPlist

  plistNeedsUpdate = (/= Just plist) <$> sudoReadFile plistPath

  installPlist :: Property OSDarwin
  installPlist =
    property' ("plist " <> plistPath) $ \_ -> liftIO $ do
      sudoInstall "644" plistPath (Just plist)
      pure MadeChange

  isLoaded =
    (readProcess "launchctl" ["print", "system/" <> launchdLabel] >> pure True)
      `catchIO` const (pure False)

  -- A loaded daemon is not enough: the one-shot job may have failed (eg.
  -- wg-quick was missing when it ran at load time), so check the interface
  -- itself and reload the job if it is down.
  interfaceUp :: Property OSDarwin
  interfaceUp =
    check (not <$> isInterfaceUp) reloadJob
      `describe` ("wireguard interface " <> ifName <> " up")

  -- On macOS the kernel interface is utunN: only wg-quick knows the wg0 name,
  -- through /var/run/wireguard/wg0.name, so `wg show wg0` never works.
  isInterfaceUp =
    boolSystem
      "sudo"
      [ Param "-n"
      , Param "/bin/sh"
      , Param "-c"
      , Param $
          "n=$(cat /var/run/wireguard/" <> ifName <> ".name 2>/dev/null) && "
            <> wg
            <> " show \"$n\" >/dev/null 2>&1"
      ]

  -- `launchctl kickstart` blocks forever when launchd is waiting for a
  -- missing executable to appear, so unload and load the job again instead.
  reloadJob :: Property OSDarwin
  reloadJob =
    tightenTargets $
      scriptProperty
        [ "sudo launchctl bootout system/" <> launchdLabel <> " 2>/dev/null || true"
        , "sudo launchctl bootstrap system " <> plistPath
        ]
        `assume` MadeChange

  loadPlist :: Property OSDarwin
  loadPlist =
    tightenTargets $
      cmdProperty "sudo" ["launchctl", "bootstrap", "system", plistPath]
        `assume` MadeChange

  launchdLabel = "net.hydra.wireguard." <> ifName
  plistPath = "/Library/LaunchDaemons" </> launchdLabel <> ".plist"
  wgQuick = "/opt/homebrew/bin/wg-quick"
  wg = "/opt/homebrew/bin/wg"

  -- Not using 'Propellor.Property.Darwin.running' because it forces
  -- KeepAlive, whereas `wg-quick up` exits once the interface is up.
  plist =
    unlines
      [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
      , "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">"
      , "<plist version=\"1.0\">"
      , "<dict>"
      , "    <key>Label</key><string>" <> launchdLabel <> "</string>"
      , "    <key>ProgramArguments</key>"
      , "    <array>"
      , "        <string>" <> wgQuick <> "</string>"
      , "        <string>up</string>"
      , "        <string>" <> ifName <> "</string>"
      , "    </array>"
      , "    <key>EnvironmentVariables</key>"
      , "    <dict>"
      , "        <key>PATH</key><string>/opt/homebrew/bin:/opt/homebrew/sbin:/usr/bin:/bin:/usr/sbin:/sbin</string>"
      , "    </dict>"
      , "    <key>RunAtLoad</key><true/>"
      , "    <key>KeepAlive</key><false/>"
      , "    <key>StandardOutPath</key><string>/var/log/wireguard-" <> ifName <> ".log</string>"
      , "    <key>StandardErrorPath</key><string>/var/log/wireguard-" <> ifName <> ".log</string>"
      , "</dict>"
      , "</plist>"
      ]

-- | Reads a root-only file through sudo, 'Nothing' if it does not exist.
sudoReadFile :: FilePath -> IO (Maybe String)
sudoReadFile f =
  (Just <$> readProcess "sudo" ["cat", f])
    `catchIO` const (pure Nothing)

-- | Installs a directory (when content is 'Nothing') or a file owned by root
-- with the given mode. File content goes through a user-private temporary
-- file so that secrets never appear on a command line.
sudoInstall :: String -> FilePath -> Maybe String -> IO ()
sudoInstall mode target = \case
  Nothing -> run ["install", "-d", "-o", "root", "-g", "wheel", "-m", mode, target]
  Just content -> do
    tmpDir <- getTemporaryDirectory
    (tmp, h) <- openTempFile tmpDir "propellor-wg"
    setFileMode tmp (ownerReadMode `unionFileModes` ownerWriteMode)
    hPutStr h content >> hClose h
    run ["install", "-o", "root", "-g", "wheel", "-m", mode, tmp, target]
    removeFile tmp
 where
  run args = do
    ok <- boolSystem "sudo" (map Param args)
    unless ok $ error ("sudo " <> unwords (map shellEscape args) <> " failed")

-- | Private data files usually end with a newline, which would otherwise end
-- up in the configuration.
trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
