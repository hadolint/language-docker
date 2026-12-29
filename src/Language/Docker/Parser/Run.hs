{-# LANGUAGE DuplicateRecordFields #-}

module Language.Docker.Parser.Run
  ( parseRun,
    runFlags,
  )
where

import Data.Functor (($>))
import qualified Data.Set as Set
import Language.Docker.Parser.Arguments (arguments)
import Language.Docker.Parser.Prelude
import Language.Docker.Syntax

data RunFlag
  = RunFlagMount RunMount
  | RunFlagSecurity RunSecurity
  | RunFlagNetwork RunNetwork
  deriving (Show)

data RunMountArg
  = MountArgEnv Text
  | MountArgFromImage Text
  | MountArgId Text
  | MountArgMode Text
  | MountArgReadOnly Bool
  | MountArgRequired Bool
  | MountArgSharing CacheSharing
  | MountArgSize Text
  | MountArgSource SourcePath
  | MountArgTarget TargetPath
  | MountArgType MountType
  | MountArgUid Text
  | MountArgGid Text
  | MountArgRelabel Relabel
  deriving (Show)

data MountType
  = Bind
  | Cache
  | Tmpfs
  | Secret
  | Ssh
  deriving (Show)

parseRun :: (?esc :: Char) => Parser (Instruction Text)
parseRun = do
  reserved "RUN"
  Run <$> runArguments

runArguments :: (?esc :: Char) => Parser (RunArgs Text)
runArguments = do
  presentFlags <- choice [runFlags <* requiredWhitespace, pure (RunFlags mempty Nothing Nothing)]
  args <- arguments
  return $ RunArgs args presentFlags

runFlags :: (?esc :: Char) => Parser RunFlags
runFlags = do
  flags <- runFlag `sepBy` flagSeparator
  return $ foldr toRunFlags emptyFlags flags
  where
    flagSeparator = try (requiredWhitespace *> lookAhead (string "--")) <|> fail "expected flag"
    emptyFlags = RunFlags mempty Nothing Nothing
    toRunFlags (RunFlagMount m) rf@RunFlags { mount = mnt } = rf {mount = Set.insert m mnt}
    toRunFlags (RunFlagNetwork n) rf = rf {network = Just n}
    toRunFlags (RunFlagSecurity s) rf = rf {security = Just s}

runFlag :: (?esc :: Char) => Parser RunFlag
runFlag =
  choice
    [ RunFlagMount <$> runFlagMount,
      RunFlagSecurity <$> runFlagSecurity,
      RunFlagNetwork <$> runFlagNetwork
    ]

runFlagSecurity :: Parser RunSecurity
runFlagSecurity = do
  void $ string "--security="
  choice [Insecure <$ string "insecure", Sandbox <$ string "sandbox"]

runFlagNetwork :: Parser RunNetwork
runFlagNetwork = do
  void $ string "--network="
  choice [NetworkNone <$ string "none", NetworkHost <$ string "host", NetworkDefault <$ string "default"]

runFlagMount :: (?esc :: Char) => Parser RunMount
runFlagMount = do
  void $ string "--mount="
  args <- mountArgs `sepBy1` string ","
  mt <- parseTypeFromArgs args
  case mt of
    Bind -> BindMount <$> bindMount (filter (not . isMountArgType) args)
    Cache -> CacheMount <$> cacheMount (filter (not . isMountArgType) args)
    Tmpfs -> TmpfsMount <$> tmpfsMount (filter (not . isMountArgType) args)
    Secret -> SecretMount <$> secretMount (filter (not . isMountArgType) args)
    Ssh -> SshMount <$> secretMount (filter (not . isMountArgType) args)

parseTypeFromArgs :: [RunMountArg] -> Parser MountType
parseTypeFromArgs args =
  -- `notFollowedBy eof` is a trivially succeeding parser that isn't supposed to
  -- consume any input here. It's a hack that converts a simple type into a
  -- parser. This allows this function to emit parse errors after analyzing its
  -- input arguments and not consume any input.
  case filter isMountArgType args of
    [] -> Bind <$ notFollowedBy eof
    [MountArgType t] -> t <$ notFollowedBy eof
    _:_ -> fail "--mount with multiple `type` arguments"

isMountArgType :: RunMountArg -> Bool
isMountArgType (MountArgType _) = True
isMountArgType _ = False

bindMount :: [RunMountArg] -> Parser BindOpts
bindMount args =
  case validArgs "bind" allowed required args of
    Left e -> customError e
    Right as -> return $ foldr bindOpts def as
  where
    allowed = Set.fromList ["target", "source", "from", "ro", "relabel"]
    required = Set.singleton "target"
    bindOpts :: RunMountArg -> BindOpts -> BindOpts
    bindOpts (MountArgTarget path) bo = bo {bTarget = path}
    bindOpts (MountArgSource path) bo = bo {bSource = Just path}
    bindOpts (MountArgFromImage img) bo = bo {bFromImage = Just img}
    bindOpts (MountArgReadOnly ro) bo = bo {bReadOnly = Just ro}
    bindOpts (MountArgRelabel re) bo = bo {bRelabel = Just re}
    bindOpts invalid _ = error $ "unhandled " <> show invalid <> " please report this bug"

cacheMount :: [RunMountArg] -> Parser CacheOpts
cacheMount args =
  case validArgs "cache" allowed required args of
    Left e -> customError e
    Right as -> return $ foldr cacheOpts def as
  where
    allowed = Set.fromList ["target", "sharing", "id", "ro", "from", "source", "mode", "uid", "gid"]
    required = Set.singleton "target"
    cacheOpts :: RunMountArg -> CacheOpts -> CacheOpts
    cacheOpts (MountArgTarget path) co = co {cTarget = path}
    cacheOpts (MountArgSharing sh) co = co {cSharing = Just sh}
    cacheOpts (MountArgId i) co = co {cCacheId = Just i}
    cacheOpts (MountArgReadOnly ro) co = co {cReadOnly = Just ro}
    cacheOpts (MountArgFromImage img) co = co {cFromImage = Just img}
    cacheOpts (MountArgSource path) co = co {cSource = Just path}
    cacheOpts (MountArgMode m) co = co {cMode = Just m}
    cacheOpts (MountArgUid u) co = co {cUid = Just u}
    cacheOpts (MountArgGid g) co = co {cGid = Just g}
    cacheOpts invalid _ = error $ "unhandled " <> show invalid <> " please report this bug"

tmpfsMount :: [RunMountArg] -> Parser TmpOpts
tmpfsMount args =
  case validArgs "tmpfs" allowed required args of
    Left e -> customError e
    Right as -> return $ foldr tmpOpts def as
  where
    allowed = Set.fromList [ "target", "size" ]
    required = Set.singleton "target"
    tmpOpts :: RunMountArg -> TmpOpts -> TmpOpts
    tmpOpts (MountArgTarget path) t = t {tTarget = path}
    tmpOpts (MountArgSize size) t = t {tSize = Just size}
    tmpOpts invalid _ = error $ "unhandled " <> show invalid <> " please report this bug"

secretMount :: [RunMountArg] -> Parser SecretOpts
secretMount args =
  case validArgs "secret" allowed required args of
    Left e -> customError e
    Right as -> return $ foldr secretOpts def as
  where
    allowed = Set.fromList ["target", "id", "required", "source", "mode", "uid", "gid", "env"]
    required = Set.empty
    secretOpts :: RunMountArg -> SecretOpts -> SecretOpts
    secretOpts (MountArgTarget path) co = co {sTarget = Just path}
    secretOpts (MountArgId i) co = co {sCacheId = Just i}
    secretOpts (MountArgRequired r) co = co {sIsRequired = Just r}
    secretOpts (MountArgSource path) co = co {sSource = Just path}
    secretOpts (MountArgEnv e) co = co {sEnv = Just e}
    secretOpts (MountArgMode m) co = co {sMode = Just m}
    secretOpts (MountArgUid u) co = co {sUid = Just u}
    secretOpts (MountArgGid g) co = co {sGid = Just g}
    secretOpts invalid _ = error $ "unhandled " <> show invalid <> " please report this bug"

validArgs ::
  Foldable t =>
  Text ->
  Set.Set Text ->
  Set.Set Text ->
  t RunMountArg ->
  Either DockerfileError [RunMountArg]
validArgs typeName allowed required args =
  let (result, seen) = foldr checkValidArg (Right [], Set.empty) args
   in case Set.toList (Set.difference required seen) of
        [] -> result
        missing -> Left $ MissingArgument missing
  where
    checkValidArg :: RunMountArg -> (Either DockerfileError [RunMountArg], Set.Set Text) -> (Either DockerfileError [RunMountArg], Set.Set Text)
    checkValidArg _ x@(Left _, _) = x
    checkValidArg a (Right as, seen) =
      let name = toArgName a
       in case (Set.member name allowed, Set.member name seen) of
            (False, _) -> (Left (UnexpectedArgument name typeName), seen)
            (_, True) -> (Left (DuplicateArgument name), seen)
            (True, False) -> (Right (a : as), Set.insert name seen)

mountArgs :: (?esc :: Char) => Parser RunMountArg
mountArgs =
  choice
    [ mountArgEnv,
      mountArgFromImage,
      mountArgGid,
      mountArgId,
      mountArgMode,
      mountArgReadOnly,
      mountArgRelabel,
      mountArgRequired,
      mountArgSharing,
      mountArgSize,
      mountArgSource,
      mountArgTarget,
      mountArgType,
      mountArgUid
    ]

stringArg :: (?esc :: Char) => Parser Text
stringArg = choice [doubleQuotedString, someUnless "a string" (== ',')]

key :: Text -> Parser a -> Parser a
key name p = string (name <> "=") *> p

tryKeyValue' :: Text -> Text -> Parser Text
tryKeyValue' k v = try $ string' (k <> "=") *> string' v

cacheSharing :: Parser CacheSharing
cacheSharing =
  choice [Private <$ string "private", Shared <$ string "shared", Locked <$ string "locked"]

mountArgEnv :: (?esc :: Char) => Parser RunMountArg
mountArgEnv = MountArgEnv <$> key "env" stringArg

mountArgFromImage :: (?esc :: Char) => Parser RunMountArg
mountArgFromImage = MountArgFromImage <$> key "from" stringArg

mountArgGid :: (?esc :: Char) => Parser RunMountArg
mountArgGid = MountArgGid <$> key "gid" stringArg

mountArgId :: (?esc :: Char) => Parser RunMountArg
mountArgId = MountArgId <$> key "id" stringArg

mountArgMode :: (?esc :: Char) => Parser RunMountArg
mountArgMode = MountArgMode <$> key "mode" stringArg

mountArgReadOnly :: Parser RunMountArg
mountArgReadOnly =
  MountArgReadOnly
    <$> choice
          [ choiceRoExplicit,
            choiceRwExplicit,
            choiceRo,  -- these two must come last and be separate
            choiceRw
          ]
  where
    choiceRoExplicit =
      choice
        [ tryKeyValue' "ro" "true",
          tryKeyValue' "rw" "false",
          tryKeyValue' "readonly" "true",
          tryKeyValue' "readwrite" "false"
        ] $> True

    choiceRwExplicit =
      choice
        [ tryKeyValue' "rw" "true",
          tryKeyValue' "ro" "false",
          tryKeyValue' "readwrite" "true",
          tryKeyValue' "readonly" "false"
        ] $> False

    choiceRo =
      choice
        [ string' "ro",
          string' "readonly"
        ] $> True

    choiceRw =
      choice
        [ string' "rw",
          string' "readwrite"
        ] $> False

mountArgRequired :: Parser RunMountArg
mountArgRequired = MountArgRequired <$> choice
    [ choice [string "required=true",
              string "required=True"
             ] $> True,
      choice [string "required=false",
              string "required=False"
             ] $> False,
      string "required" $> True  -- This must come last in the list!
    ]

mountArgSharing :: Parser RunMountArg
mountArgSharing = MountArgSharing <$> key "sharing" cacheSharing

mountArgSize :: (?esc :: Char) => Parser RunMountArg
mountArgSize = MountArgSize <$> key "size" stringArg

mountArgSource :: (?esc :: Char) => Parser RunMountArg
mountArgSource = do
  label "source=" $ choice [string "source=", string "src="]
  MountArgSource . SourcePath <$> stringArg

mountArgTarget :: (?esc :: Char) => Parser RunMountArg
mountArgTarget = do
  label "target=" $ choice [string "target=", string "dst=", string "destination="]
  MountArgTarget . TargetPath <$> stringArg

mountArgType :: Parser RunMountArg
mountArgType = MountArgType <$> key "type" mountType

mountType :: Parser MountType
mountType =
  choice
    [ Bind <$ string "bind",
      Cache <$ string "cache",
      Tmpfs <$ string "tmpfs",
      Secret <$ string "secret",
      Ssh <$ string "ssh"
    ]

mountArgUid :: (?esc :: Char) => Parser RunMountArg
mountArgUid = MountArgUid <$> key "uid" stringArg

mountArgRelabel :: Parser RunMountArg
mountArgRelabel =
  MountArgRelabel
    <$> choice
          [ key "relabel" relabel,
            RelabelShared <$ string "z",
            RelabelPrivate <$ string "Z"
          ]

relabel :: Parser Relabel
relabel = choice [RelabelShared <$ string "shared", RelabelPrivate <$ string "private"]

toArgName :: RunMountArg -> Text
toArgName (MountArgEnv _) = "env"
toArgName (MountArgFromImage _) = "from"
toArgName (MountArgGid _) = "gid"
toArgName (MountArgId _) = "id"
toArgName (MountArgMode _) = "mode"
toArgName (MountArgReadOnly _) = "ro"
toArgName (MountArgRequired _) = "required"
toArgName (MountArgSharing _) = "sharing"
toArgName (MountArgSize _) = "size"
toArgName (MountArgSource _) = "source"
toArgName (MountArgTarget _) = "target"
toArgName (MountArgType _) = "type"
toArgName (MountArgUid _) = "uid"
toArgName (MountArgRelabel _) = "relabel"
