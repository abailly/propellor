-- This is the main configuration file for Propellor, and is used to build
-- the propellor program.    https://propellor.branchable.com/
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import qualified Amaru
import Anubis (anubisConfigured, anubisPort)
import Base (OS)
import Caddy (CGIConfiguration (..), CaddyConfiguration (..), Matcher (..), ReverseProxyOption (..), Transport (..), caddyServiceConfiguredFor, caddySiteConfigured)
import Cardano (CardanoNetwork (..))
import qualified Cardano
import qualified CardanoUp
import Llama (CacheType (..), LlamaConfig (..), LlamaModel (..), PoolingType (..), llamaService)
import Propellor
import Propellor.Base (combineModes, liftIO, removeDirectoryRecursive, withPrivData, (</>))
import qualified Propellor.Property.Apt as Apt
import qualified Propellor.Property.Brew as Brew
import qualified Propellor.Property.Cron as Cron
import qualified Propellor.Property.Darwin as Darwin
import qualified Propellor.Property.Docker as Docker
import Propellor.Property.File (FileWriteMode (..))
import qualified Propellor.Property.File as File
import Propellor.Property.Firewall (Chain (..), ConnectionState (..), Proto (..), Rules (..), Table (..), Target (..), rule)
import qualified Propellor.Property.Firewall as Firewall
import qualified Propellor.Property.Git as Git
import qualified Propellor.Property.Nginx as Nginx
import qualified Propellor.Property.Ssh as Ssh
import qualified Propellor.Property.Sudo as Sudo
import qualified Propellor.Property.Systemd as Systemd
import qualified Propellor.Property.Tor as Tor
import Propellor.Property.User (homedir)
import qualified Propellor.Property.User as User
import Propellor.Types.MetaTypes (MetaType (..), MetaTypes)
import Propellor.Utilities (doesDirectoryExist, doesFileExist, readProcess)
import qualified Radicle
import Rust (rustInstalled)
import System.Posix (groupModes, otherExecuteMode, otherReadMode, ownerExecuteMode, ownerModes, ownerReadMode, ownerWriteMode, setGroupIDMode)
import User (commonUserSetup)
import Web (htmlDir, htpasswdPath, httpsWebSite, passwordProtected, wwwDataGrp, wwwDataUser)
import qualified Wireguard

main :: IO ()
main = defaultMain hosts

-- The hosts propellor knows about.
hosts :: [Host]
hosts = [clermont, cardano, mac_mini_1, mac_mini_2]

basePackages :: [String]
basePackages =
  [ "etckeeper"
  , "ssh"
  , "jq"
  , "tmux"
  , "dstat"
  , "git"
  , "emacs-nox"
  , "silversearcher-ag"
  , "direnv"
  , "python3-pip"
  , "dstat"
  , "btop"
  , "dmidecode"
  , "hwinfo"
  , "sqlite3"
  , "hdparm"
  , "fontconfig"
  , "autoconf"
  , "automake"
  , "libtool"
  ]

removedPackages :: [String]
removedPackages = ["tcpdump"]

-- * Wireguard VPN (hub-and-spoke through cardano.hydra.bzh)

--
-- Public keys are obtained from each host's private key (stored as
-- @PrivFile "wireguard-key"@) with:
--
-- > propellor --dump <host> 'PrivFile "wireguard-key"' | wg pubkey
--
-- Clients with an invalid (eg. empty) key are skipped by the hub.

wgHub :: Wireguard.WgPeer
wgHub = Wireguard.WgPeer "cardano.hydra.bzh" "2QT3xr2E3+3S81sbjKK6FeUKzZ7jmACsdLFxsDgpFQs=" "10.10.0.1"

wgHubEndpoint :: Wireguard.Endpoint
wgHubEndpoint = Wireguard.Endpoint "95.217.84.233" 51820

wgClermont, wgMacMini1, wgMacMini2, wgLaptop :: Wireguard.WgPeer
wgClermont = Wireguard.WgPeer "clermont" "z6iOVvevcGvxoAy0c/3nePF+shhlPk0kLEYs8FpVbzo=" "10.10.0.3"
wgMacMini1 = Wireguard.WgPeer "mac-mini.local" "flYqACOXcjWYw2he0Tqh4J8o2P8CT17wpSwmjQxBgmU=" "10.10.0.4"
wgMacMini2 = Wireguard.WgPeer "mac-mini-2.local" "6uyW6LP8mpucffapVtencVm3pDx/M5Rr1z2knVymr3c=" "10.10.0.5"
wgLaptop = Wireguard.WgPeer "mbp" "yTk0UCITWKGIRMeOTioEsvfiE+dhPYxOlaZ2oePVpgA=" "10.10.0.6"

wgClients :: [Wireguard.WgPeer]
wgClients = [wgClermont, wgMacMini1, wgMacMini2, wgLaptop]

-- An example host.
mac_mini_1 :: Host
mac_mini_1 =
  host "mac-mini.local" $
    props
      & osDarwin ARM64
      & User.spinUser user
      & Brew.upgrade
      & macProps
      & Darwin.running (llamaServer user $ llamaConfig "gpustack/bge-m3-GGUF:Q8_0" wgMacMini1)
      & Wireguard.darwinClientInstalled (Wireguard.peerAddress wgMacMini1) wgHub wgHubEndpoint
 where
  user = User "arnaudbailly"

mac_mini_2 :: Host
mac_mini_2 =
  host "mac-mini-2.local" $
    props
      & osDarwin ARM64
      & User.spinUser user
      & Brew.upgrade
      & macProps
      & Darwin.running (llamaServer user conf)
      & Wireguard.darwinClientInstalled (Wireguard.peerAddress wgMacMini2) wgHub wgHubEndpoint
 where
  user = User "arnaud"
  conf =
    (llamaConfig "unsloth/Devstral-Small-2-24B-Instruct-2512-GGUF:Q4_K_M" wgMacMini2)
      { llamaEmbeddings = False
      , llamaVerbose = True
      , llamaMaxSlot = 1
      , llamaCacheType = (Q8_0, Q8_0)
      }

macProps :: Property Darwin
macProps =
  Brew.installed "git"
    <> Brew.installed "sqlite"
    <> Brew.installed "htop"
    <> Brew.installed "llama.cpp"

llamaConfig :: String -> Wireguard.WgPeer -> LlamaConfig
llamaConfig model peer =
  LlamaConfig
    { llamaModel = HuggingFaceModel model Nothing
    , llamaEmbeddings = True
    , llamaPort = 9900
    , llamaHost = Wireguard.peerAddress peer
    , llamaPooling = Cls
    , llamaContextSize = 32768
    , llamaMaxBatchSize = 4096
    , llamaMaxLayersInVRAM = 99
    , llamaVerbose = False
    , llamaMaxSlot = 4
    , llamaCacheType = (F16, F16)
    }

llamaServer :: User -> LlamaConfig -> Darwin.Service
llamaServer user config = llamaService user config

clermont :: Host
clermont =
  host "clermont" $
    props
      & osDebian Unstable X86_64
      & alias "www.punkachien.net"
      & alias "clermont.lan"
      & Ssh.authorizedKeys root hostContext
      & Ssh.noPasswords
      & Apt.stdSourcesList
      & Apt.unattendedUpgrades
      & Apt.update
      & Apt.installed
        ( basePackages
            <> [ "podman"
               , "catatonit"
               , "yaml2json"
               , "nodejs"
               , "npm"
               , "debootstrap"
               , "librocksdb-dev"
               , "libclang-dev"
               , "just"
               , "yq"
               , "ncdu"
               ]
        )
      & Apt.removed removedPackages
      & Apt.autoRemove
      & installNix
      & File.hasContent "/etc/nix/nix.conf" nixConf
      & Systemd.started "nix-daemon.service"
      & Tor.installed
      & Ssh.installed
      & Systemd.persistentJournal
      & setupUser user
      ! Cardano.setup user "11.0.1" Preview
      ! CardanoUp.install
      & File.dirExists "/var/www"
      & File.ownerGroup "/var/www" user userGrp
      & cgitInstalled
      -- TODO: configure pacific-war service
      -- TODO: configure cgit with caddy : https://www.nite07.com/en/posts/cgit/
      & senseiServerInstalled
      & lambdaServerInstalled
      & radsimServerInstalled
      & caddyServiceConfiguredFor user
      & caddySiteConfigured senseiPankzsoftNet senseiCaddyConfiguration Nothing
      & caddySiteConfigured lambdaPankzsoftNet lambdaCaddyConfiguration Nothing
      & caddySiteConfigured ecomodelPankzsoftNet ecomodelCaddyConfiguration Nothing
      & caddySiteConfigured radPankzsoftNet radCaddyConfiguration (Just "app.htpasswd")
      & caddySiteConfigured punkachienNet punkachienCaddyConfiguration Nothing
      & caddySiteConfigured ciPunkachienNet ciCaddyConfiguration (Just "ci.htpasswd")
      & caddySiteConfigured pacificWarPankzsoftNet pacificWarCaddyConfiguration Nothing
      & caddySiteConfigured cgitPunkachienNet cgitCaddyConfiguration Nothing
      & Apt.removed ["nginx"]
      & rustInstalled user
      & haskellInstalled
      & dockerComposeInstalled
      & Docker.installed
      & Cron.runPropellor (Cron.Times "30 * * * *")
      & Radicle.radicleInstalledFor user
        `onChange` Radicle.seeding user "/home/curry/.radicle" (map ((`Radicle.SeedAll` []) . Radicle.unrid) ciRepos)
      & Radicle.radicleCIInstalled user ciPunkachienNet Radicle.trustedNodes ciRepos
      & Wireguard.clientInstalled (Wireguard.peerAddress wgClermont) wgHub wgHubEndpoint
      & firewall
 where
  root = User "root"
  user = User "curry"
  userGrp = Group "curry"
  nixGrp = Group "nixbld"
  dockerGrp = Group "docker"
  punkachienNet = "www.punkachien.net"
  senseiPankzsoftNet = "sensei.pankzsoft.net"
  pacificWarPankzsoftNet = "pacific-war.pankzsoft.net"
  lambdaPankzsoftNet = "lambda.pankzsoft.net"
  ecomodelPankzsoftNet = "ecomodel.punkachien.net"
  radPankzsoftNet = "rad.pankzsoft.net"
  ciPunkachienNet = "ci.punkachien.net"
  cgitPunkachienNet = "git.punkachien.net"
  ciRepos =
    [ "rad:zbGJqNBuvVCFJcX8H862sUn1SuCe"
    , "rad:z3PQYrvBT8B2zP3XdGoXdUd2Enftc"
    , "rad:z28SSH7hyCTu387guFhtPXYxcwtUs"
    , "rad:z3mEwM9vyHQn67j3sYdg7hgHXDJ3X"
    , "rad:z26Q59PxzzVuQE3CihddLq1PZJQqU"
    ]

  senseiCaddyConfiguration = ReverseProxy "127.0.0.1" 23456 []
  lambdaCaddyConfiguration = ReverseProxy "127.0.0.1" 7890 []
  ecomodelCaddyConfiguration = ReverseProxy "127.0.0.1" 8989 []
  radCaddyConfiguration = WithBasicAuth $ ReverseProxy "127.0.0.1" 8901 []
  punkachienCaddyConfiguration = StaticFiles "/var/www/punkachien.net/public_html"
  ciCaddyConfiguration = WithBasicAuth $ StaticFiles (htmlDir ciPunkachienNet)
  pacificWarCaddyConfiguration = ReverseProxy "127.0.0.1" 8888 []

  dockerComposeInstalled =
    Apt.installed ["docker-compose-plugin", "docker-buildx-plugin"]
      `requires` Docker.installed
      `requires` Apt.setSourcesListD ["deb [arch=amd64] https://download.docker.com/linux/debian bookworm stable"] "docker"
      `requires` Apt.trustsKey dockerKey

  setupUser u =
    propertyList ("Configured hacking " <> show u) $
      props
        & commonUserSetup u
        & User.hasGroup u nixGrp
        & User.hasGroup u dockerGrp
        & User.hasGroup u wwwDataGrp
        & Git.cloned user "https://github.com/abailly/dotfiles" "/home/curry/dotfiles" Nothing
        & File.hasContent "/home/curry/sensei/hooks/update" senseiUpdateHook
          `requires` stackInstalled
          `requires` Git.bareRepo "sensei" user Git.NotShared
          `onChange` ( "/home/curry/sensei/hooks/update"
                         `File.mode` combineModes [ownerReadMode, ownerWriteMode, ownerExecuteMode]
                     )
          `onChange` File.ownerGroup "/home/curry/sensei/hooks/update" user userGrp
        & File.dirExists "/home/curry/.config"
        & File.ownerGroup "/home/curry/.config" user userGrp
        & File.dirExists ("/home/curry/.config" </> "sensei")
        & File.ownerGroup ("/home/curry/.config" </> "sensei") user userGrp
        & File.hasPrivContent "/home/curry/.config/sensei/client.json" anyContext

  senseiUpdateHook =
    [ "#!/usr/bin/env bash"
    , "# A script to build references"
    , ""
    , "branch=$1"
    , "old_commit=$2"
    , "new_commit=$3"
    , ""
    , "if expr \"${branch}\" : '.*/tags/.*' > /dev/null 2>&1; then"
    , "  echo \"got tag ${branch}, not building\""
    , "  exit 0"
    , "fi"
    , ""
    , "echo \"building $branch at $new_commit\""
    , ""
    , "build_dir=\"/tmp/$branch\""
    , ""
    , "[[ -d \"$build_dir\" ]] ||  mkdir -p \"$build_dir\""
    , ""
    , "# extract commit to build directory"
    , "git archive --worktree-attributes $new_commit | tar x -C \"$build_dir\""
    , ""
    , "pushd \"$build_dir\""
    , "export PATH=${HOME}/.ghcup/bin:$PATH"
    , ""
    , "./build.hs"
    , ""
    , "if [[ refs/heads/master == \"$branch\" ]]; then"
    , "  [[ -d ${HOME}/.local/bin ]] || mkdir -p ${HOME}/.local/bin"
    , "  [[ -f ${HOME}/.local/bin/sensei-exe ]] && rm ${HOME}/.local/bin/sensei-exe"
    , "  cp \"$build_dir/bin/sensei-exe\" ${HOME}/.local/bin/"
    , "  sudo systemctl restart sensei"
    , "fi"
    ]

  nixConf =
    [ "max-jobs = 6"
    , "cores = 0"
    , "trusted-users = root curry"
    , "keep-derivations = true"
    , "keep-outputs = true"
    , "experimental-features = nix-command flakes"
    , "substituters = https://cache.nixos.org https://hydra.iohk.io https://iohk.cachix.org https://cache.iog.io https://cardano-scaling.cachix.org https://cache.zw3rk.com"
    , "trusted-public-keys = iohk.cachix.org-1:DpRUyj7h7V830dp/i6Nti+NEO2/nhblbov/8MW7Rqoo= hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ= cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY= cardano-scaling.cachix.org-1:RKvHKhGs/b6CBDqzKbDk0Rv6sod2kPSXLwPzcUQg9lY= loony-tools:pr9m4BkM/5/eSTZlkQyRt57Jz7OMBxNSUiMC4FkcNfk="
    ]

  haskellInstalled =
    check
      doesNotHaveHaskell
      ( userScriptProperty
          user
          [ "export BOOTSTRAP_HASKELL_NONINTERACTIVE=1"
          , "curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org | sh"
          ]
      )
      `requires` Apt.installed
        [ "build-essential"
        , "curl"
        , "libffi-dev"
        , "libffi7"
        , "libgmp-dev"
        , "libgmp10"
        , "libncurses-dev"
        , "libncurses6"
        , "libtinfo6"
        ]
      `describe` "GHCUp toolchain installed"

  doesNotHaveHaskell = do
    home <- User.homedir user
    not <$> doesDirectoryExist (home </> ".ghcup" </> "bin")

  nixVersion = "2.24.12"

  shouldInstallNix =
    not . (nixVersion `elem`) . words <$> readProcess "/nix/var/nix/profiles/default/bin/nix" ["--version"]

  installNix =
    check
      shouldInstallNix
      ( scriptProperty
          [ "curl -o install-nix-" <> nixVersion <> " https://releases.nixos.org/nix/nix-" <> nixVersion <> "/install"
          , "chmod +x ./install-nix-" <> nixVersion
          , "./install-nix-" <> nixVersion <> " --daemon < /dev/null"
          ]
      )
      `describe` ("Nix " <> nixVersion <> " installed")

  stackInstalled =
    check
      shouldInstallStack
      ( scriptProperty
          [ "curl -o install-stack -sSL https://get.haskellstack.org/"
          , "/bin/sh install-stack -d /usr/local/bin"
          ]
      )
      `describe` "Stack 2.11.1 installed"

  shouldInstallStack = do
    hasStack <- doesFileExist "/usr/local/bin/stack"
    if hasStack
      then not . ("2.11.1," `elem`) . words <$> readProcess "/usr/local/bin/stack" ["--version"]
      else pure True

  punkachien =
    [ "server {"
    , "    listen 80;"
    , "    listen [::]:80;"
    , "    "
    , "    root /var/www/punkachien.net/public_html;"
    , "    index index.html index.htm index.nginx-debian.html;"
    , "    "
    , "    server_name www.punkachien.net punkachien.net;"
    , "    "
    , "    listen 443 ssl; # managed by Certbot"
    , ""
    , "    # RSA certificate"
    , "    ssl_certificate /etc/letsencrypt/live/www.punkachien.net/fullchain.pem; # managed by Certbot"
    , "    ssl_certificate_key /etc/letsencrypt/live/www.punkachien.net/privkey.pem; # managed by Certbot"
    , ""
    , "    include /etc/letsencrypt/options-ssl-nginx.conf; # managed by Certbot"
    , ""
    , "    # Redirect non-https traffic to https"
    , "    if ($scheme != \"https\") {"
    , "        return 301 https://$host$request_uri;"
    , "    } # managed by Certbot"
    , ""
    , "    location / {"
    , "            try_files $uri $uri/ =404;"
    , "    }"
    , "}"
    ]

  ciWebConfig =
    [ "server {"
    , "    listen 80;"
    , "    listen [::]:80;"
    , "    "
    , "    root /var/www/ci.punkachien.net/public_html;"
    , "    index index.html index.htm index.nginx-debian.html;"
    , "    "
    , "    server_name ci.punkachien.net;"
    , "    "
    , "    listen 443 ssl; # managed by Certbot"
    , ""
    , "    auth_basic           \"Restricted Access\";"
    , "    auth_basic_user_file " <> htpasswdPath ciPunkachienNet <> ";"
    , ""
    , "    # RSA certificate"
    , "    ssl_certificate /etc/letsencrypt/live/ci.punkachien.net/fullchain.pem; # managed by Certbot"
    , "    ssl_certificate_key /etc/letsencrypt/live/ci.punkachien.net/privkey.pem; # managed by Certbot"
    , ""
    , "    include /etc/letsencrypt/options-ssl-nginx.conf; # managed by Certbot"
    , ""
    , "    # Redirect non-https traffic to https"
    , "    if ($scheme != \"https\") {"
    , "        return 301 https://$host$request_uri;"
    , "    } # managed by Certbot"
    , ""
    , "    location / {"
    , "            try_files $uri $uri/ =404;"
    , "    }"
    , "}"
    ]

  cgit =
    [ "server {"
    , "    server_name  git.pankzsoft.net;"
    , ""
    , "    root /var/www/git.pankzsoft.net/public_html;"
    , "    index index.html index.htm index.nginx-debian.html;"
    , "    "
    , "    server_name git.pankzsoft.net;"
    , "    "
    , "    listen 443 ssl; # managed by Certbot"
    , ""
    , "    # RSA certificate"
    , "    ssl_certificate /etc/letsencrypt/live/git.pankzsoft.net/fullchain.pem; # managed by Certbot"
    , "    ssl_certificate_key /etc/letsencrypt/live/git.pankzsoft.net/privkey.pem; # managed by Certbot"
    , ""
    , "    include /etc/letsencrypt/options-ssl-nginx.conf; # managed by Certbot"
    , ""
    , "    # Redirect non-https traffic to https"
    , "    if ($scheme != \"https\") {"
    , "        return 301 https://$host$request_uri;"
    , "    } # managed by Certbot"
    , ""
    , "    try_files $uri @cgit;"
    , ""
    , "    location @cgit {"
    , "        include          fastcgi_params;"
    , "        fastcgi_param    SCRIPT_FILENAME /usr/lib/cgit/cgit.cgi;"
    , "        fastcgi_pass     unix:/run/fcgiwrap.socket;"
    , ""
    , "        fastcgi_param    PATH_INFO    $uri;"
    , "        fastcgi_param    QUERY_STRING $args;"
    , "        fastcgi_param    HTTP_HOST    $server_name;"
    , "        fastcgi_param    REQUEST_METHOD  $request_method;"
    , "        fastcgi_param    CONTENT_TYPE  $content_type;"
    , "        fastcgi_param    CONTENT_LENGTH  $content_length;"
    , "        fastcgi_param    GATEWAY_INTERFACE  CGI/1.1;"
    , "        fastcgi_param    SERVER_SOFTWARE  nginx;"
    , "        fastcgi_param    SCRIPT_NAME  $fastcgi_script_name;"
    , "        fastcgi_param    REQUEST_URI  $request_uri;"
    , "        fastcgi_param    DOCUMENT_URI  $document_uri;"
    , "        fastcgi_param    DOCUMENT_ROOT  $document_root;"
    , "        fastcgi_param    SERVER_PROTOCOL  $server_protocol;"
    , "        fastcgi_param    REMOTE_ADDR  $remote_addr;"
    , "        fastcgi_param    REMOTE_PORT  $remote_port;"
    , "        fastcgi_param    SERVER_ADDR  $server_addr;"
    , "        fastcgi_param    SERVER_PORT  $server_port;"
    , "        fastcgi_param    SERVER_NAME  $server_name;"
    , "    }"
    , ""
    , "    location ~ \\.(css|gif|jpg|png|ico)$ {"
    , "        root /usr/share/cgit/ ;"
    , "        try_files $uri $uri/ =404 ;"
    , "    }"
    , "}"
    ]

  firewall :: Property OS
  firewall =
    propertyList "firewall accepts ssh and web " $
      props
        & flush INPUT
        & firewallPreamble
        & Firewall.rule INPUT Filter ACCEPT (InIFace "wg0")
        & Firewall.rule INPUT Filter ACCEPT (Proto TCP :- DPort (Port 22))
        & Firewall.rule INPUT Filter ACCEPT (Proto TCP :- DPort (Port 80))
        & Firewall.rule INPUT Filter ACCEPT (Proto TCP :- DPort (Port 443))
        & Firewall.rule INPUT Filter ACCEPT (Proto TCP :- DPort (Port 5551))
        & Firewall.rule INPUT Filter ACCEPT (Proto TCP :- DPort (Port 3001))
        & Firewall.rule INPUT Filter ACCEPT (Proto TCP :- DPort (Port 3000))
        & Firewall.rule INPUT Filter ACCEPT (Proto TCP :- DPort (Port 9003))
        & Firewall.rule INPUT Filter ACCEPT (Proto TCP :- DPort (Port 8776))
        & dropEverything

  lambdaServerInstalled :: Property OS
  lambdaServerInstalled =
    property' "λ service running" $ \w ->
      do
        dir <- liftIO $ homedir user
        ensureProperty
          w
          ( propertyList "λ service configured" $
              props
                & File.hasContent "/etc/systemd/system/lambda.service" (lambdaService dir)
                & Systemd.enabled "lambda"
                & Systemd.restarted "lambda"
          )

  lambdaService dir =
    [ "[Unit]"
    , "Description=Lambda Server"
    , "After=multi-user.target"
    , ""
    , "[Service]"
    , "Type=simple"
    , "ExecStart=" <> dir </> ".local" </> "bin" </> "lambda --server"
    , "KillSignal = SIGINT"
    , "RestartKillSignal = SIGINT"
    , "StandardOutput=journal"
    , "StandardError=journal"
    , "SyslogIdentifier=lambda"
    , ""
    , "LimitNOFILE=32768"
    , ""
    , "Restart=on-failure"
    , "RestartSec=15s"
    , "StartLimitIntervalSec=0"
    , "WorkingDirectory=" <> dir </> ".config" </> "lambda"
    , "User=curry"
    , "Group=curry"
    , ""
    , "[Install]"
    , "WantedBy=multi-user.target"
    ]

  radsimServerInstalled :: Property OS
  radsimServerInstalled =
    property' "λ service running" $ \w ->
      do
        dir <- liftIO $ homedir user
        ensureProperty
          w
          ( propertyList "Radicle simulator service configured" $
              props
                & File.hasContent "/etc/systemd/system/radsim.service" (radsimService dir)
                & File.dirExists "/home/curry/.config/radsim/"
                & File.ownerGroup "/home/curry/.config/radsim" user userGrp
                & Systemd.enabled "radsim"
                & Systemd.restarted "radsim"
          )

  radsimService dir =
    [ "[Unit]"
    , "Description=Radicle Simulator Server"
    , "After=multi-user.target"
    , ""
    , "[Service]"
    , "Type=simple"
    , "ExecStart=" <> dir </> ".local" </> "bin" </> "radicle-sim"
    , "KillSignal = SIGINT"
    , "RestartKillSignal = SIGINT"
    , "StandardOutput=journal"
    , "StandardError=journal"
    , "SyslogIdentifier=radsim"
    , ""
    , "LimitNOFILE=32768"
    , ""
    , "Restart=on-failure"
    , "RestartSec=15s"
    , "StartLimitIntervalSec=0"
    , "WorkingDirectory=" <> dir </> ".config" </> "radsim"
    , "User=curry"
    , "Group=curry"
    , ""
    , "[Install]"
    , "WantedBy=multi-user.target"
    ]

  senseiServerInstalled :: Property OS
  senseiServerInstalled =
    withPrivData (PrivFile "sensei-server-jwk") hostContext $ \getPrivDataPwd ->
      property' "sensei service running" $ \w -> getPrivDataPwd $ \(PrivData serverKey) -> do
        dir <- liftIO $ homedir user
        ensureProperty
          w
          ( propertyList "service configured" $
              props
                & File.dirExists (dir </> ".config")
                & File.ownerGroup (dir </> ".config") user userGrp
                & File.dirExists (dir </> ".config" </> "sensei")
                & File.ownerGroup (dir </> ".config" </> "sensei") user userGrp
                & File.hasContent (dir </> ".config" </> "sensei" </> "sensei.jwk") [serverKey]
                & File.hasContent (dir </> ".sensei.environment") (senseiEnv dir serverKey)
                & File.hasContent "/etc/systemd/system/sensei.service" (senseiService dir)
                & Systemd.enabled "sensei"
                & Systemd.restarted "sensei"
          )

  senseiEnv dir serverKey =
    [ "SENSEI_SERVER_CONFIG_DIR=" <> dir </> ".config" </> "sensei"
    , "SENSEI_SERVER_KEY=" <> serverKey
    , "SENSEI_SERVER_NAME=sensei.pankzsoft.net"
    , "SENSEI_SERVER_PORT=23456"
    , "SENSEI_SERVER_ROOT_USER=arnaud"
    , "SENSEI_SERVER_ROOT_PASSWORD=[\"a0PpgdW5p18oVNdHGlvwqw==\",\"JDJiJDEwJFl5Tm5lYlUzbno2bVRMYkZFanR1b3VtaFNXbVVpcURBRkN0bnJuazEvdUtxVGJYVEhmVENH\"]"
    , "ENVIRONMENT=prod"
    ]

  senseiService dir =
    [ "[Unit]"
    , "Description=Sensei"
    , "After=multi-user.target"
    , ""
    , "[Service]"
    , "EnvironmentFile=" <> dir </> ".sensei.environment"
    , "Type=simple"
    , "ExecStart=" <> dir </> ".local" </> "bin" </> "sensei-exe server"
    , "KillSignal = SIGINT"
    , "RestartKillSignal = SIGINT"
    , "StandardOutput=journal"
    , "StandardError=journal"
    , "SyslogIdentifier=sensei"
    , ""
    , "LimitNOFILE=32768"
    , ""
    , "Restart=on-failure"
    , "RestartSec=15s"
    , "StartLimitIntervalSec=0"
    , "WorkingDirectory=~"
    , "User=curry"
    , "Group=curry"
    , ""
    , "[Install]"
    , "WantedBy=multi-user.target"
    ]

cgitCaddyConfiguration :: CaddyConfiguration
cgitCaddyConfiguration =
  WithBasicAuth $
    Directives
      [ NamedMatcher "statics" ["/cgit.css", "/cgit.js", "/cgit.png", "/favicon.ico"]
      , Handle (Name "statics") [StaticFiles "/usr/share/cgit"]
      , Handle
          "*"
          [ ReverseProxy
              "localhost"
              8999
              [ Transport
                  ( FastCGI
                      [ ("DOCUMENT_ROOT", "/usr/lib/cgit")
                      , ("SCRIPT_FILENAME", "/usr/lib/cgit/cgit.cgi")
                      ]
                  )
              ]
          ]
      ]

dirExists :: FilePath -> RevertableProperty UnixLike UnixLike
dirExists directory = ensureDirExists <!> ensureDirDoesNotExist
 where
  ensureDirExists = File.dirExists directory

  ensureDirDoesNotExist =
    check (not <$> doesDirectoryExist directory) $
      property (directory ++ " does not exist") $
        makeChange $
          liftIO $
            removeDirectoryRecursive directory

cgitInstalled :: Property OS
cgitInstalled =
  tightenTargets $
    propertyList "cgit installed" $
      props
        & Apt.installed ["git", "cgit", "fcgiwrap"]
        & User.accountFor (User "git")
        & User.hasLoginShell (User "git") "/usr/bin/git-shell"
        & gitUserHasAuthorizedKeys authorizedKeys
        & gitRepositories ["dotfiles", "lambda-nantes"]
        & bareRepoDefaultBranch (User "git") "lambda-nantes" "main"
        & User.hasGroup (User "www-data") (Group "git")
        & "/etc/cgitrc"
          `File.hasContent` [ "clone-url=https://git.pankzsoft.net/$CGIT_REPO_URL git@git.pankzsoft.net:$CGIT_REPO_URL"
                            , "enable-http-clone=1"
                            , "root-title=Pankzsoft git repositories"
                            , "root-desc="
                            , "enable-index-owner=0"
                            , "snapshots=tar.gz"
                            , "enable-git-config=1"
                            , "scan-path=/home/git"
                            , "virtual-root=/"
                            ]
          `describe` "cgit configured"
        & Systemd.started "cgit"
          `requires` File.hasContent "/etc/systemd/system/cgit.service" cgitService
 where
  cgitService =
    [ "[Unit]"
    , "Description=CGI web interface to the Git SCM"
    , "After=network.target"
    , ""
    , "[Service]"
    , "Type=exec"
    , "ExecStart=fcgiwrap -f -p \"/usr/lib/cgit/cgit.cgi\" -s tcp:127.0.0.1:8999"
    , ""
    , "[Install]"
    , "WantedBy=multi-user.target"
    ]
  gitRepositories =
    flip describe "Git repositories present"
      . mconcat
      . map (\repo -> Git.bareRepo repo (User "git") Git.SharedAll)

  gitUserHasAuthorizedKeys =
    flip describe "Git authorized users configured"
      . mconcat
      . map (Ssh.authorizedKey (User "git"))

  authorizedKeys =
    [ "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIC8aDeQyneOJA8KJegRWsJyf7qWbyKet5j0GACCDw7KS arnaud@Arnaud-MBP-Perso.local"
    , "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIPKjKQVBrq9YUm7nOrcMXXWJnw7lfUk9wp3/MWrfEhgH xavier.vdw@gmail.com"
    , "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAABAQDCjxwnPDdr0lQqKiQbDpNaCdvbiNbT1afswe1eIaEk/1wKuAYu4fs/V6QdvHeLhheNOpGC6WOe6eGd07aBp65MPeQm/NhLgsw9PAbQ9zYi+ReoyXYbfwqqEArZIMvlwUqNAuwoG2Q+LtUVChYSn4N+COrWgpzKyfSwh97/0KjtFdm9jfekteaIeFzfl3Fq1sLotBw2fWoLi0tzbKs2J8Q1NxgdmcS9StUw6xIUZ0dDc9b8wC85gvPQS2TrnIh1hfhe5753n6V/48quKrCBBlzHJlwyseaVihChJiDIkqCigerVD4jN2BmEucLMOEiGaXunpVftsGuYRoQ5so7Jd1HH"
    ]

cardano :: Host
cardano =
  host "cardano.hydra.bzh" $
    props
      & osDebian Unstable X86_64
      & Apt.stdSourcesList
      & Apt.unattendedUpgrades
      & Apt.update `onChange` Apt.safeUpgrade
      & Apt.installed ["etckeeper"]
      & Apt.installed ["ssh", "jq", "tmux", "dstat", "podman", "uidmap", "slirp4netns", "passt"]
      & Apt.autoRemove
      & Ssh.installed
      & Tor.installed
      & Tor.hiddenServiceAvailable "ssh" (Port 22)
      & Tor.hiddenServiceAvailable "radicle" (Port 8776)
      & User.hasSomePassword (User "root")
      & File.dirExists "/var/www"
      & File.ownerGroup "/var/www" user userGrp
      & Cron.runPropellor (Cron.Times "30 * * * *")
      & Systemd.persistentJournal
      & firewall
      & Cardano.setup user "11.0.1" Mainnet
        `requires` commonUserSetup user
      & Sudo.enabledFor user
      & Radicle.radicleSeedInstalled "curry"
      & Radicle.radicleCIInstalled user ciHydraBzh Radicle.trustedNodes reposCI
        `requires` caddySiteConfigured ciHydraBzh ciCaddyConfiguration (Just "ci.htpasswd")
        `requires` File.ownerGroup "/var/www/ci.hydra.bzh/public_html" seedUser seedGrp
        `requires` File.ownerGroup "/var/www/ci.hydra.bzh" seedUser seedGrp
        `requires` dirExists "/var/www/ci.hydra.bzh/public_html"
        `requires` dirExists "/var/www/ci.hydra.bzh"
      & Wireguard.serverInstalled wgHub wgClients
      & caddyServiceConfiguredFor user
      & caddySiteConfigured lambdaNantesFr lambdaNantesConfiguration Nothing
      & caddySiteConfigured lambdaNantes lambdaNantesConfiguration Nothing
        --        `requires` anubisConfigured lambdaNantes (htmlDir lambdaNantes)
        `requires` makeWebDir lambdaNantes
      & caddySiteConfigured lambdaFrance lambdaFranceConfiguration Nothing
        `requires` makeWebDir "lambdafrance.fr"
      & caddySiteConfigured pankzsoftNet pankzsoftNetConfiguration Nothing
        `requires` makeWebDir "pankzsoft.net"
      & hasLfiCron configFile user
        `requires` hasLfiConfig user userGrp
 where
  makeWebDir domain =
    File.ownerGroup ("/var/www/" <> domain <> "/public_html") user userGrp
      `requires` File.ownerGroup ("/var/www/" <> domain) user userGrp
      `requires` dirExists ("/var/www/" <> domain <> "/public_html")
      `requires` dirExists ("/var/www/" <> domain)

  user = User "curry"
  userGrp = Group "curry"

  seedUser = User "seed"
  seedGrp = Group "seed"

  lambdaNantes = "lambdanant.es"
  lambdaNantesFr = "lambdanantes.fr"
  ciHydraBzh = "ci.hydra.bzh"
  lambdaNantesConfiguration = StaticFiles (htmlDir lambdaNantes)

  lambdaFrance = "lambdafrance.fr"
  lambdaFranceConfiguration = StaticFiles (htmlDir lambdaFrance)

  pankzsoftNet = "pankzsoft.net"
  pankzsoftNetConfiguration =
    Directives
      [ -- pdf-embeddings container, published with `-p 127.0.0.1:8081:8080`
        -- (8080 is taken by radicle-httpd); /programme is stripped.
        -- The page uses relative URLs (api/search), which only resolve under
        -- /programme/ when the trailing slash is present
        Redirect "/programme" "/programme/"
      , HandlePath "/programme*" [ReverseProxy "127.0.0.1" pdfEmbeddingsPort []]
      , StaticFiles (htmlDir pankzsoftNet)
      ]
  pdfEmbeddingsPort = 8081
  configFile = "/home/curry/.config/lfi/lfi.config"

  -- ReverseProxy "127.0.0.1" anubisPort [HeaderUp "X-Real-Ip" "{remote_host}"]
  ciCaddyConfiguration = WithBasicAuth $ StaticFiles (htmlDir ciHydraBzh)

  reposCI =
    [ Radicle.RID "rad:z43MuaHvu2aQBXNT2rRZZWwW4nooq"
    , Radicle.RID "rad:zdkPMhEkSkK7dwQuoLgS1CQ4CAqw"
    , Radicle.RID "rad:z2WXmoGCTkZ4UauYjFJjcTfJQuEvE"
    , Radicle.RID "rad:z4G3FVTQJChcbGMAUQkSeR5yyuzor"
    ]

hasLfiCron :: FilePath -> User -> Property OS
hasLfiCron configFile user =
  property' ("Configure calendar extraction for " <> show user) $ \w -> do
    home <- liftIO $ User.homedir user
    ensureProperty
      w
      ( Cron.job "actions populaires" (Cron.Times "50 * * * *") user home lfiCmd
          -- The latter is needed to run podman as user as by default it requires
          -- systemd "account" for the user
          -- https://oneuptime.com/blog/post/2026-03-18-use-loginctl-enable-linger-rootless-podman/view
          <> (tightenTargets $ scriptProperty ["loginctl enable-linger " <> show userName] `assume` MadeChange)
      )
 where
  User userName = user
  lfiCmd =
    "podman run --rm "
      <> "-v \""
      <> configFile
      <> "\":/etc/lfi.conf:ro "
      <> "-v /home/curry/.cache/lfi:/data "
      <> "-v /var/www/pankzsoft.net/public_html:/out "
      <> "lfi sync"

-- Pulls configuration file from private data
-- This still requires manual login from the host
hasLfiConfig :: User -> Group -> Property OS
hasLfiConfig user group =
  withPrivData (PrivFile "lfi.config") (Context "cardano.hydra.bzh") $ \getLfiConfig ->
    property' "configure lfi" $ \w -> do
      getLfiConfig $ \(PrivData lfiConfig) -> do
        home <- liftIO $ User.homedir user
        ensureProperty
          w
          ( File.hasContentProtected (home </> ".config" </> "lfi" </> "lfi.config") (lines lfiConfig)
              `requires` dirExists (home </> ".config" </> "lfi")
              `requires` dirExists (home </> ".config")
              `requires` dirExists (home </> ".cache" </> "lfi")
              `requires` dirExists (home </> ".cache")
              <> File.applyPath home ".config/lfi/lfi.config" (\f -> File.ownerGroup f user group)
              <> File.applyPath home ".cache/lfi" (\f -> File.ownerGroup f user group)
          )

firewall :: Property OS
firewall =
  propertyList "firewall accepts ssh, web, and Cardano relay " $
    props
      & flush INPUT
      & firewallPreamble
      & Firewall.rule INPUT Filter ACCEPT (InIFace "wg0")
      & Firewall.rule INPUT Filter ACCEPT (Proto TCP :- DPort (Port 22))
      & Firewall.rule INPUT Filter ACCEPT (Proto TCP :- DPort (Port 80))
      & Firewall.rule INPUT Filter ACCEPT (Proto TCP :- DPort (Port 443))
      & Firewall.rule INPUT Filter ACCEPT (Proto TCP :- DPort (Port 3001))
      & Firewall.rule INPUT Filter ACCEPT (Proto TCP :- DPort (Port 5001))
      & Firewall.rule INPUT Filter ACCEPT (Proto TCP :- DPort (Port 5002))
      & Firewall.rule INPUT Filter ACCEPT (Proto TCP :- DPort (Port 8776))
      & Firewall.rule INPUT Filter ACCEPT (Proto UDP :- DPort (Port 51820))
      -- let Wireguard clients reach each other through the hub
      & Firewall.rule FORWARD Filter ACCEPT (InIFace "wg0" :- OutIFace "wg0")
      & dropEverything

-- | A basic rule to drop every input packet
--
--  This should be used as last clause for a bunch of rules, like:
dropEverything :: Property Linux
dropEverything = rule INPUT Filter DROP Everything

-- | Drop all rules for given chain.
--
--  Useful at start of configuration of firewall rules
flush :: Chain -> Property OS
flush chain =
  property ("flushing all rules for chain " <> show chain) $
    liftPropellor $
      toResult <$> boolSystem "iptables" (map Param ["-F", show chain])

firewallPreamble :: Property (MetaTypes '[ 'Targeting 'OSDebian, 'Targeting 'OSBuntish])
firewallPreamble =
  propertyList "standard firewall preamble rules (opens lo and docker0)" $
    props
      & Firewall.installed
      & Firewall.rule INPUT Filter ACCEPT (Ctstate [ESTABLISHED, RELATED])
      & Firewall.rule INPUT Filter ACCEPT (InIFace "lo")

dockerKey :: Apt.AptKey
dockerKey =
  Apt.AptKey "docker" $
    unlines
      [ "-----BEGIN PGP PUBLIC KEY BLOCK-----"
      , ""
      , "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"
      , "YT90qFF93M3v01BbxP+EIY2/9tiIPbrd"
      , "=0YYh"
      , "-----END PGP PUBLIC KEY BLOCK-----"
      ]

bareRepoDefaultBranch :: User -> FilePath -> String -> Property UnixLike
bareRepoDefaultBranch user repo branch =
  userScriptProperty
    user
    [ "GIT_DIR=" <> repo <> " git symbolic-ref HEAD refs/heads/" ++ branch
    ]
    `changesFileContent` (repo </> "HEAD")
    `describe` ("git repo at " ++ repo ++ " has default branch " ++ branch)
