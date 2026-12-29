{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | Checks every @foreign import ccall@ in @src\/@ against the SDL headers it claims to bind.
--
-- Each import's Haskell signature is translated into a C function pointer type and cast to the C
-- function. The C compiler answers every cast with the real prototype, and the two are compared
-- argument by argument and by return value: pointer, integer of some width, float, bool, enum,
-- struct passed by value, void. A difference that changes which registers or bytes a call uses
-- fails the test, unless the C function is listed in @test\/ffi-signatures-known.txt@ with a
-- reason. Differences that keep the bits in place (a @bool@ read as @CInt@, an enum passed as
-- @int@, a discarded return value) are counted and accepted.
--
-- Imports inside a conditional compilation block (@#if@) are platform-specific and are skipped.
--
-- Needs clang, which prints the real types, and the SDL headers; the library is not linked.
-- Set @FFI_SIGNATURES_VERBOSE=1@ to list the accepted differences and the skipped imports.
module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (foldM, forM_, guard, unless, when)
import qualified Data.Map.Strict as Map
import Data.Char (isAlpha, isAlphaNum, isDigit, isLower, isSpace, isUpper, toLower)
import Data.IORef
import Data.List (dropWhileEnd, intercalate, isInfixOf, isPrefixOf, nub, sort, sortOn, stripPrefix)
import Data.Maybe (fromMaybe, mapMaybe)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getDirectoryContents,
                         getCurrentDirectory, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath (joinPath, makeRelative, splitPath, takeDirectory, takeExtension, (</>))
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import System.Process (proc, readCreateProcessWithExitCode)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  root <- findRoot
  sources <- listSources (root </> "src")
  texts <- mapM (\p -> (p,) <$> readFile p) sources
  known <- loadKnown (root </> "test" </> "ffi-signatures-known.txt")
  verbose <- maybe False (== "1") <$> lookupEnv "FFI_SIGNATURES_VERBOSE"
  let imports = concatMap (extractImports root) texts
      guarded = [im | im <- imports, imGuarded im]
      candidates = [im | im <- imports, not (imGuarded im), imCName im `notElem` ["wrapper", "dynamic"]]
  cbRef <- newIORef (0 :: Int, [])
  unknownRef <- newIORef []
  let env = Env (collectTypeDefs texts) cbRef unknownRef
  probes <- mapM (\(i, im) -> makeProbe env i im) (zip [1 :: Int ..] candidates)
  (cbCount, cbLines) <- readIORef cbRef
  -- SDL.h leaves the Vulkan header out, and the bindings import from it
  let header = ["#include <stdint.h>", "#include <string.h>", "#include <SDL3/SDL.h>", "#include <SDL3/SDL_vulkan.h>",
                "#include \"helpers.h\"", ""]
      body = header ++ reverse cbLines ++ concatMap prLines probes
      offset = length header + cbCount
      -- two lines per probe: the typedef and the cast
      linesOf i = [offset + 2 * (i - 1) + 1, offset + 2 * (i - 1) + 2]
  tmp <- (</> "sdl3-hs-ffi-signatures") <$> getTemporaryDirectory
  _ <- try (removeDirectoryRecursive tmp) :: IO (Either SomeException ())
  createDirectoryIfMissing True tmp
  let cFile = tmp </> "check.c"
  writeFile cFile (unlines body)
  compiler <- findClang
  case compiler of
    Nothing -> do
      hPutStrLn stderr "ffi-signatures: no clang found (set CC=/path/to/clang); gcc does not print the types this check needs"
      exitFailure
    Just cc -> do
      inc <- includeFlags root
      putStrLn ("ffi-signatures: " ++ show (length probes) ++ " imports in " ++ show (length (nub (map imFile candidates))) ++
                " files; " ++ show (length guarded) ++ " skipped (inside #if)")
      putStrLn ("  compiler: " ++ cc ++ "; headers: " ++ unwords inc)
      (_, _, err) <- readCreateProcessWithExitCode (proc cc (["-fsyntax-only", "-Wcast-function-type", "-Wcast-function-type-strict", "-Wno-unknown-warning-option",
                                   "-ferror-limit=0"] ++ inc ++ [cFile])) ""
      let diags = Map.fromListWith (++) [(dLine d, [d]) | d <- parseDiags cFile err]
          findings = concat [findingsOf pr (concat [Map.findWithDefault [] l diags | l <- linesOf (prIndex pr)]) | pr <- probes]
          critical = [f | f <- findings, fSev f == Critical]
          unlisted = [f | f <- critical, not (Map.member (fCName f) known)]
          accepted = [f | f <- findings, fSev f == Accepted]
          codes = Map.toAscList (Map.fromListWith (+) [(fCode f, 1 :: Int) | f <- accepted])
          stale = [n | n <- Map.keys known, n `notElem` map fCName critical]
          -- errors on the probe lines belong to the imports; anywhere else the check file itself is broken
          stray = [d | (l, ds') <- Map.toAscList diags, l `notElem` concatMap linesOf [1 .. length probes],
                        d <- ds', dKind d == "error"]
      unknown <- readIORef unknownRef
      forM_ stray $ \d -> putStrLn ("FAIL check.c:" ++ show (dLine d) ++ ": " ++ dMsg d)
      forM_ (sortOn fCName unlisted) $ \f ->
        putStrLn ("FAIL " ++ fCName f ++ " (" ++ fHsName f ++ " at " ++ makeRelative root (fFile f) ++ ":" ++ show (fLine f) ++
                  "): " ++ fCode f ++ ": " ++ fDetail f)
      forM_ (sortOn fCName [f | f <- critical, Map.member (fCName f) known]) $ \f ->
        putStrLn ("known " ++ fCName f ++ ": " ++ fCode f ++ ": " ++ fDetail f)
      forM_ (sort stale) $ \n -> putStrLn ("note  " ++ n ++ " is listed as known but matches its header on this platform")
      putStrLn ("  accepted differences: " ++ show (length accepted) ++ " (" ++ intercalate ", " [k ++ " " ++ show v | (k, v) <- codes] ++ ")")
      forM_ unknown $ \u -> putStrLn ("note  unresolved Haskell type " ++ u ++ " assumed to be a pointer")
      when verbose $ forM_ (sortOn (\f -> (fFile f, fLine f)) accepted) $ \f -> putStrLn ("  " ++ fCName f ++ ": " ++ fDetail f)
      when verbose $ forM_ (sortOn (\im -> (imFile im, imLine im)) guarded) $ \im ->
        putStrLn ("  skipped " ++ last (words (imCName im)) ++ " at " ++ makeRelative root (imFile im) ++ ":" ++ show (imLine im))
      _ <- try (removeDirectoryRecursive tmp) :: IO (Either SomeException ())
      unless (null unlisted && null stray) exitFailure
      exitSuccess

-- | A difference between an import and its C prototype. 'Critical' fails the test unless the C
-- function is listed as known.
data Finding = Finding
  { fCName :: String
  , fFile :: FilePath
  , fLine :: Int
  , fHsName :: String
  , fCode :: String
  , fDetail :: String
  , fSev :: Severity
  }

data Severity = Critical | Accepted deriving (Eq, Show)

-- | One import as two lines of C: a function pointer type mirroring the Haskell signature, and a
-- cast of the C function to it.
data Probe = Probe
  { prIndex :: Int
  , prImport :: Import
  , prLines :: [String]
  , prArgs :: [Res]
  , prRet :: Res
  }

data Import = Import
  { imFile :: FilePath
  , imLine :: Int
  , imCName :: String
  , imHsName :: String
  , imSig :: String
  , imGuarded :: Bool
  }

data Diag = Diag { dLine :: Int, dKind :: String, dMsg :: String }

------------------------------------------------------------------------
-- Locating things

-- | The directory holding sdl3.cabal, searched upwards from the working directory and from the
-- executable, so the test behaves the same under cabal and from a shell.
findRoot :: IO FilePath
findRoot = do
  cwd <- getCurrentDirectory
  exeDir <- takeDirectory <$> getExecutablePath
  let candidates = nub (ancestors cwd ++ ancestors exeDir)
  found <- foldM (\acc d -> case acc of
                     Just _ -> return acc
                     Nothing -> do
                       ok <- doesFileExist (d </> "sdl3.cabal")
                       return (if ok then Just d else Nothing))
                 Nothing candidates
  case found of
    Just root -> return root
    Nothing -> do
      hPutStrLn stderr "ffi-signatures: sdl3.cabal not found above the working directory or the executable"
      exitFailure
  where
    ancestors p = let parts = splitPath p in [joinPath (take n parts) | n <- [length parts, length parts - 1 .. 1]]

listSources :: FilePath -> IO [FilePath]
listSources dir = do
  entries <- getDirectoryContents dir
  fmap concat $ mapM (\e -> do
    let p = dir </> e
    isDir <- doesDirectoryExist p
    if isDir then listSources p else return [p | takeExtension p `elem` [".hs", ".hsc"]])
    (sort [e | e <- entries, e /= ".", e /= ".."])

-- | clang, which prints the real type of every cast; gcc only says that types differ.
findClang :: IO (Maybe String)
findClang = do
  env <- lookupEnv "CC"
  foldM (\acc c -> case acc of
            Just _ -> return acc
            Nothing -> do
              r <- try (readCreateProcessWithExitCode (proc c ["--version"]) "") :: IO (Either SomeException (ExitCode, String, String))
              return $ case r of
                Right (_, out, _) | "clang" `isInfixOf` map toLower out -> Just c
                _ -> Nothing)
        Nothing (maybe [] (: []) env ++ ["cc", "clang"])

-- | Include flags for the SDL headers: what pkg-config says, then $SDL_CFLAGS, then the vendored
-- submodule, then the usual places. The project's own include/ comes first for helpers.h.
includeFlags :: FilePath -> IO [String]
includeFlags root = do
  pkg <- tryCmd "pkg-config" ["--cflags", "sdl3"]
  env <- lookupEnv "SDL_CFLAGS"
  let sub = root </> "SDL3" </> "include"
  subExists <- doesDirectoryExist sub
  let own = ["-I" ++ root </> "include"]
  return $ own ++ case (maybe [] words pkg, maybe [] words env, subExists) of
    (flags@(_ : _), _, _) -> flags
    (_, flags@(_ : _), _) -> flags
    (_, _, True) -> ["-I" ++ sub]
    _ -> map ("-I" ++) ["/usr/local/include", "/usr/include", "/opt/homebrew/include"]

tryCmd :: String -> [String] -> IO (Maybe String)
tryCmd c args = do
  r <- try (readCreateProcessWithExitCode (proc c args) "") :: IO (Either SomeException (ExitCode, String, String))
  return $ case r of
    Right (ExitSuccess, out, _) -> Just out
    _ -> Nothing

------------------------------------------------------------------------
-- Haskell sources

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

identChar :: Char -> Bool
identChar c = isAlphaNum c || c == '_' || c == '\''

-- | Drops a @--@ comment, which is what can follow an import or a type on the same line.
stripComment :: String -> String
stripComment = go Nothing
  where
    go _ [] = []
    go prev (c : rest)
      | c == '-', ('-' : _) <- rest, maybe True isSpace prev = []
      | otherwise = c : go (Just c) rest

indented :: String -> Bool
indented [] = False
indented (c : _) = isSpace c

breakOn :: String -> String -> Maybe (String, String)
breakOn pat = go ""
  where
    go acc s
      | pat `isPrefixOf` s = Just (acc, drop (length pat) s)
      | otherwise = case s of
          [] -> Nothing
          (c : cs) -> go (acc ++ [c]) cs

-- | Every @foreign import ccall@, with the CPP nesting it sits in. Imports inside a @#if@ are
-- platform- or version-conditional and are skipped by the caller.
extractImports :: FilePath -> (FilePath, String) -> [Import]
extractImports root (path, text) = go (0 :: Int) (1 :: Int) (map stripComment (lines text)) []
  where
    go _ _ [] acc = reverse acc
    go depth n (l : rest) acc
      | startsWith "#if" || startsWith "#ifdef" || startsWith "#ifndef" = go (depth + 1) (n + 1) rest acc
      | startsWith "#endif" = go (max 0 (depth - 1)) (n + 1) rest acc
      | Just (im, consumed) <- parseImport (makeRelative root path) (depth > 0) n l rest =
          go depth (n + consumed) (drop (consumed - 1) rest) (im : acc)
      | otherwise = go depth (n + 1) rest acc
      where
        startsWith w = case words l of
          (x : _) -> x == w
          [] -> False

-- | @foreign import ccall [safe|unsafe] "C_name" hsName :: sig@, where the name and the signature
-- may sit on indented continuation lines. Returns the import and how many lines it takes.
parseImport :: FilePath -> Bool -> Int -> String -> [String] -> Maybe (Import, Int)
parseImport file guarded n l rest = do
  s0 <- stripPrefix "foreign import ccall" (dropWhile isSpace l)
  let s1 = dropWhile isSpace s0
      s2 = case break isSpace s1 of
             (w, r) | w `elem` ["unsafe", "safe", "interruptible"] -> dropWhile isSpace r
             _ -> s1
  (cname, s3) <- case s2 of
    ('"' : _) -> do
      (nm, r) <- breakOn "\"" (drop 1 s2)
      return (nm, dropWhile isSpace r)
    _ -> return ("", s2)
  -- the Haskell name and `::` follow, possibly on the next line
  let gather acc ls' count
        | "::" `isInfixOf` acc = (acc, count)
        | otherwise = case ls' of
            (m : ms) | indented m -> gather (acc ++ " " ++ m) ms (count + 1)
            _ -> (acc, count)
      (text, taken) = gather s3 rest 0
      (hname, afterName) = span identChar (dropWhile isSpace text)
      -- a line may end with the arrow and a line comment; the comment is cut before parsing
      needMore s = null (words s) || last (dropWhileEnd isSpace s) `elem` ("->([,`" :: String)
      cont s ls kk
        | needMore s, (m : ms) <- ls, indented m, not (all isSpace m) =
            cont (s ++ " " ++ dropWhile isSpace m) ms (kk + 1)
        | otherwise = (unwords (words s), kk)
  restSig <- stripPrefix "::" (dropWhile isSpace afterName)
  let (sig, k2) = cont (dropWhile isSpace restSig) (drop taken rest) 0
  guard (not (null hname))
  return (Import file n cname hname sig guarded, 1 + taken + k2)

-- | @type@ and @newtype@ declarations of all of src\/: the types of foreign imports are full of
-- newtypes over @CInt@ and synonyms for callbacks. For a newtype the right-hand side is its
-- representation.
data TypeDef = TypeDef { tdIsNewtype :: Bool, tdParams :: [String], tdRhs :: String }

collectTypeDefs :: [(FilePath, String)] -> Map.Map String TypeDef
collectTypeDefs texts =
  foldl (\m (k, v) -> Map.insertWith (\_ old -> old) k v m) Map.empty (concatMap perFile texts)
  where
    perFile (_, t) = go (map stripComment (lines t))
      where
        go [] = []
        go (l : ls) = case tryDef l ls of
          Just (name, td, consumed) -> (name, td) : go (drop consumed ls)
          Nothing -> go ls

    -- `type X a b = rhs` or `newtype X = Ctor rhs`; the right-hand side may continue on the next line
    tryDef l ls
      | Just r <- defOf "type" False = Just r
      | Just r <- defOf "newtype" True = Just r
      | otherwise = Nothing
      where
        defOf keyword isNew = do
          after0 <- stripPrefix keyword (dropWhile isSpace l)
          guard (case after0 of
                   (c : _) -> isSpace c
                   [] -> False)
          let after = dropWhile isSpace after0
              (name, afterName) = span identChar after
          guard (case name of
                   (c : _) -> isUpper c
                   [] -> False)
          let (beforeEq, restEq) = break (== '=') afterName
              params = [w | w@(c : _) <- words beforeEq, all identChar w, isLower c]
              (rhs, n) = continue isNew (drop 1 restEq) ls 0
          guard (not (null rhs))
          -- the lines after this one that the right-hand side ran onto
          return (name, TypeDef isNew params (if isNew then representation rhs else rhs), n)

        -- the right-hand side is unfinished while it ends on an operator or an open bracket
        continue isNew r ms n
          | need r, (m : ms') <- ms, indented m, not (all isSpace m) = continue isNew (r ++ " " ++ m) ms' (n + 1)
          | otherwise = (unwords (words r), n)
          where
            -- a newtype is complete once it names a constructor and a field type
            need s
              | isNew = length (words s) < 2 || last s `elem` "={(" || ("{" `isInfixOf` s && not ("}" `isInfixOf` s))
              | otherwise = null (words s) || last s `elem` ("->([,\\" :: String)

        -- `Ctor T`, `Ctor (T)` or `Ctor { field :: T }`, then `deriving`
        representation rhs =
          let body = unwords (takeWhile (/= "deriving") (splitTokens rhs))
          in if "{" `isInfixOf` body
               then unwords (words (takeWhile (/= '}') (drop 2 (dropWhile (/= ':') body))))
               else stripParens (unwords (drop 1 (splitTokens body)))

-- | Splits on spaces that are not inside brackets.
splitTokens :: String -> [String]
splitTokens = filter (not . null) . go (0 :: Int) ""
  where
    go _ acc [] = [acc]
    go d acc (c : cs)
      | c `elem` "([" = go (d + 1) (acc ++ [c]) cs
      | c `elem` ")]" = go (d - 1) (acc ++ [c]) cs
      | isSpace c, d == 0 = acc : go 0 "" (dropWhile isSpace cs)
      | otherwise = go d (acc ++ [c]) cs

-- | Splits a function type on its top-level arrows.
splitArrows :: String -> [String]
splitArrows = filter (not . null) . go (0 :: Int) ""
  where
    go _ acc [] = [acc]
    go d acc (c : cs)
      | c `elem` "([" = go (d + 1) (acc ++ [c]) cs
      | c `elem` ")]" = go (d - 1) (acc ++ [c]) cs
      | d == 0, c == '-', ('>' : cs') <- cs = acc : go 0 "" cs'
      | otherwise = go d (acc ++ [c]) cs

stripParens :: String -> String
stripParens s
  | ('(' : rest) <- s, not (null rest), last rest == ')', balanced (init rest) (0 :: Int) =
      stripParens (init rest)
  | otherwise = s
  where
    balanced [] d = d == 0
    balanced (c : cs) d
      | c `elem` "([" = balanced cs (d + 1)
      | c `elem` ")]" = d > 0 && balanced cs (d - 1)
      | otherwise = balanced cs d

------------------------------------------------------------------------
-- Haskell types as C ABI classes

-- | How a value travels in a call: in a pointer register, as an integer of some width, in a float
-- register, as a one-byte bool, or not at all.
data Cls = P | I | F | B | V deriving (Eq, Show)

data Res = Res { resC :: String, resCls :: Cls, resSize :: Int, resSign :: Char }

pointer, voidRes :: Res
pointer = Res "void *" P 8 ' '
voidRes = Res "void" V 0 ' '

data Env = Env
  { envDefs :: Map.Map String TypeDef
  , envCb :: IORef (Int, [String])      -- callback typedefs emitted so far
  , envUnknown :: IORef [String]
  }

prim :: Map.Map String Res
prim = Map.fromList
  [ ("CChar", Res "char" I 1 's'), ("CSChar", Res "signed char" I 1 's'), ("CUChar", Res "unsigned char" I 1 'u')
  , ("CBool", Res "_Bool" B 1 'u'), ("CShort", Res "short" I 2 's'), ("CUShort", Res "unsigned short" I 2 'u')
  , ("CInt", Res "int" I 4 's'), ("CUInt", Res "unsigned int" I 4 'u'), ("CLong", Res "long" I 8 's')
  , ("CULong", Res "unsigned long" I 8 'u'), ("CLLong", Res "long long" I 8 's'), ("CULLong", Res "unsigned long long" I 8 'u')
  , ("CSize", Res "size_t" I 8 'u'), ("CWchar", Res "wchar_t" I 4 's'), ("CFloat", Res "float" F 4 ' ')
  , ("CDouble", Res "double" F 8 ' '), ("Word8", Res "uint8_t" I 1 'u'), ("Word16", Res "uint16_t" I 2 'u')
  , ("Word32", Res "uint32_t" I 4 'u'), ("Word64", Res "uint64_t" I 8 'u'), ("Int8", Res "int8_t" I 1 's')
  , ("Int16", Res "int16_t" I 2 's'), ("Int32", Res "int32_t" I 4 's'), ("Int64", Res "int64_t" I 8 's')
  , ("Int", Res "long" I 8 's'), ("Word", Res "unsigned long" I 8 'u'), ("Double", Res "double" F 8 ' ')
  , ("Float", Res "float" F 4 ' '), ("Bool", Res "_Bool" B 1 'u'), ("#{type size_t}", Res "size_t" I 8 'u')
  ]

-- | A Haskell type used in a foreign import: its C spelling and the class of its ABI. Callback
-- types get a typedef of their own.
resolveType :: Env -> String -> IO Res
resolveType env = go (0 :: Int)
  where
    go depth ty0
      | depth > 12 = unknown ty
      | ty == "" = return voidRes
      | ty == "Ptr" || "Ptr " `isPrefixOf` ty || "StablePtr " `isPrefixOf` ty = return pointer
      | ty == "CString" = return pointer { resC = "char *" }
      | "FunPtr " `isPrefixOf` ty = resolveFn env (stripParens (drop 7 ty))
      | Just r <- Map.lookup ty prim = return r
      | otherwise = case splitTokens ty of
          (h : as) | Just td <- Map.lookup h (envDefs env) ->
            let rhs = if tdIsNewtype td then tdRhs td else substitute (tdParams td) as (tdRhs td)
            in if null rhs
                 then unknown ty
                 else if length (splitArrows rhs) > 1 then resolveFn env rhs else go (depth + 1) rhs
          _ -> unknown ty
      where
        ty = stripParens (trim ty0)
    unknown ty = do
      modifyIORef' (envUnknown env) (\us -> if ty `elem` us then us else ty : us)
      return pointer

substitute :: [String] -> [String] -> String -> String
substitute params args rhs = unwords [fromMaybe t (lookup t (zip params args)) | t <- splitTokens rhs]

-- | Segments of a signature keep the spaces around the arrows: arguments and the result.
signatureParts :: String -> ([String], String)
signatureParts sig = case splitArrows sig of
  [] -> ([], "()")
  segs -> (map trim (init segs), trim (last segs))

-- | The result type of an IO action, otherwise the type itself.
dropIO :: String -> String
dropIO t = fromMaybe t (stripPrefix "IO " t)

resolveFn :: Env -> String -> IO Res
resolveFn env sig = do
  let (argTys, retTy) = signatureParts sig
  args <- mapM (resolveType env) argTys
  ret <- resolveType env (dropIO retTy)
  (n, acc) <- readIORef (envCb env)
  let name = "hs_cb_" ++ show (n + 1)
      cArgs = if null args then "void" else intercalate ", " (map resC args)
  writeIORef (envCb env) (n + 1, ("typedef " ++ resC ret ++ " " ++ name ++ "(" ++ cArgs ++ ");") : acc)
  return pointer { resC = name ++ " *" }

makeProbe :: Env -> Int -> Import -> IO Probe
makeProbe env i im = do
  let (argTys, retTy) = signatureParts (imSig im)
  args <- mapM (resolveType env) argTys
  ret <- resolveType env (dropIO retTy)
  let cArgs = if null args then "void" else intercalate ", " (map resC args)
      name = "hs_" ++ show i
      cName = last (words (imCName im))
  return Probe
    { prIndex = i
    , prImport = im
    , prArgs = args
    , prRet = ret
    , prLines =
        [ "typedef " ++ resC ret ++ " (*" ++ name ++ ")(" ++ cArgs ++ ");"
        , "void probe_" ++ show i ++ "(void) { (void)(" ++ name ++ ")" ++ cName ++ "; }"
        ]
    }

------------------------------------------------------------------------
-- C types as the compiler prints them

-- | (kind, size in bytes, signedness, parameters of a function pointer). Kinds: @int@, @float@,
-- @double@, @bool@, @void@, @struct@, @union@, @enum@, @FN@ for any function pointer, @P@ for
-- any other pointer.
data Node = Node String Int Char

-- | A C type, down to what the ABI cares about.
data CType
  = CBase String Int Char     -- kind, size, sign
  | CPtr CType
  | CFn CType [CType] Bool    -- result, parameters, variadic
  | CArr CType

data Suffix = SParams [CType] Bool | SArray

type P a = [String] -> Maybe (a, [String])

cTokens :: String -> [String]
cTokens [] = []
cTokens (c : cs)
  | isSpace c = cTokens cs
  | c == '.' = "..." : cTokens (drop 2 cs)
  | c == '_' || isAlpha c = let (w, r) = span (\x -> isAlphaNum x || x == '_') (c : cs) in w : cTokens r
  | otherwise = [c] : cTokens cs

quals :: [String]
quals = ["const", "volatile", "restrict"]

-- | Words that begin a type; any other identifier is the name of what is declared. Clang expands
-- typedefs in the types it prints, so a type never begins with a typedef name.
typeWords :: [String]
typeWords =
  ["_Atomic", "unsigned", "signed", "struct", "enum", "union", "long", "char", "short", "int", "float",
   "double", "_Bool", "bool", "void", "wchar_t"] ++ quals

-- | The base type of a declaration. These types are canonical, so a remaining name is a typedef
-- the compiler could not open; it is taken for a 4-byte integer.
cSpecs :: P CType
cSpecs = loop False []
  where
    loop unsigned ws ts = case ts of
      (w : r)
        | w `elem` ("_Atomic" : quals) -> loop unsigned ws r
        | w == "unsigned" -> loop True ws r
        | w == "signed" -> loop unsigned ws r
        | w `elem` ["struct", "enum", "union"] -> case r of
            -- an anonymous tag is printed as its spelling, in parentheses
            ("(" : r') -> (\(_, r'') -> (CBase w 0 ' ', r'')) <$> takeGroup 0 [] r'
            (_n : r') -> Just (CBase w 0 ' ', r')
            [] -> Nothing
        | w == "long", ("long" : r') <- r -> loop unsigned (ws ++ ["long", "long"]) r'
        | w `elem` ["char", "short", "int", "long", "float", "double", "_Bool", "bool", "void", "wchar_t"] ->
            loop unsigned (ws ++ [w]) r
      _ -> Just (finish unsigned ws ts)
    finish unsigned ws ts = (CBase k sz sign', ts)
      where
        (k, sz, sign')
          | null ws = ("int", 4, 's')
          | w == "void" = ("void", 0, ' ')
          | w == "float" = ("float", 4, ' ')
          | w == "double" = ("double", 8, ' ')
          | w == "wchar_t" = ("int", 4, 's')
          | w `elem` ["_Bool", "bool"] = ("bool", 1, 'u')
          | "long" `isInfixOf` w = ("int", 8, if unsigned then 'u' else 's')
          | "char" `isInfixOf` w = ("int", 1, if unsigned then 'u' else 's')
          | "short" `isInfixOf` w = ("int", 2, if unsigned then 'u' else 's')
          | otherwise = ("int", 4, if unsigned then 'u' else 's')
        w = unwords ws

-- | Everything up to the closing parenthesis that matches the opening one just consumed.
takeGroup :: Int -> [String] -> P [String]
takeGroup d acc ts = case ts of
  [] -> Nothing
  (")" : r) | d == 0 -> Just (acc, r)
            | otherwise -> takeGroup (d - 1) (acc ++ [")"]) r
  ("(" : r) -> takeGroup (d + 1) (acc ++ ["("]) r
  (w : r) -> takeGroup d (acc ++ [w]) r

-- | A type as clang prints it: the base type, then an abstract declarator.
cTypeOf :: P CType
cTypeOf ts = do
  (base, r) <- cSpecs ts
  declarator base r

-- | The declarator after the base type: pointers, optionally a parenthesised declarator, then
-- parameter lists or array bounds. A declarator is read from its innermost group outwards, so the
-- type a level states is the one handed to its group, and the innermost level owns the result:
-- @int (*(*)(int))(double)@ is a pointer to a function of int returning a pointer to a function
-- of double returning int.
declarator :: CType -> P CType
declarator outer ts = do
  let (ptrs, ts1) = span (\w -> w == "*" || w `elem` quals) ts
      ts2 = case ts1 of
        (w : r) | all identChar w, not (w `elem` typeWords) -> r   -- the name of what is declared
        _ -> ts1
  (core, ts3) <- case ts2 of
    ("(" : r) | not (isParamList r) -> (\(g, r') -> (Just g, r')) <$> takeGroup 0 [] r
    _ -> Just (Nothing, ts2)
  (sufs, ts4) <- suffixesOf ts3
  let here = foldl (\t s -> applySuffix s t) (iterate CPtr outer !! length ptrs) sufs
  case core of
    Nothing -> Just (here, ts4)
    Just g -> do
      (t, rest) <- declarator here g
      guard (null rest)
      return (t, ts4)

-- | Whether the tokens after @(@ start a parameter list rather than a nested declarator.
isParamList :: [String] -> Bool
isParamList ts = case ts of
  (")" : _) -> True
  ("..." : _) -> True
  (w : _) -> w `elem` typeWords
  [] -> False

applySuffix :: Suffix -> CType -> CType
applySuffix (SParams ps var) t = CFn t ps var
applySuffix SArray t = CArr t

suffixesOf :: [String] -> Maybe ([Suffix], [String])
suffixesOf ts = case ts of
  ("(" : r) | isParamList r -> do
      ((ps, var), r') <- cParams ts
      (more, r'') <- suffixesOf r'
      return (SParams ps var : more, r'')
  ("[" : r) -> do
      r' <- skipBrackets r
      (more, r'') <- suffixesOf r'
      return (SArray : more, r'')
  _ -> return ([], ts)
  where
    skipBrackets ts' = case ts' of
      ("]" : r) -> Just r
      ("[" : r) -> skipBrackets r >>= skipBrackets
      (_ : r) -> skipBrackets r
      [] -> Nothing

cParams :: P ([CType], Bool)
cParams ("(" : r0) = go [] False r0
  where
    go acc var ts = case ts of
      (")" : r) -> Just ((reverse acc, var), r)
      ("void" : ")" : r) -> Just (([], var), r)
      ("..." : r) -> go acc True r
      _ -> do
        (t, r1) <- cTypeOf ts
        case r1 of
          ("," : r2) -> go (t : acc) var r2
          (")" : r2) -> Just ((reverse (t : acc), var), r2)
          _ -> Nothing
cParams _ = Nothing

-- | A function type as clang prints it for a function: @RET (*)(PARAMS)@. Parameters are reduced to
-- how they travel; a variadic list ends with a @VARARGS@ entry.
cParseFnType :: String -> Maybe (Node, [Node])
cParseFnType aka = do
  (t, rest) <- cTypeOf (cTokens aka)
  guard (null rest)
  case t of
    CPtr (CFn ret ps var) -> Just (classify ret, map classify ps ++ [varargs | var])
    _ -> Nothing
  where
    varargs = Node "VARARGS" 0 ' '

classify :: CType -> Node
classify (CBase k sz sg) = Node k sz sg
classify CPtr {} = Node "P" 8 ' '
classify CFn {} = Node "FN" 8 ' '   -- a function type decays to a pointer as a parameter
classify CArr {} = Node "P" 8 ' '

profile :: Node -> (String, Int, Char)
profile (Node "struct" _ _) = ("S", 0, ' ')
profile (Node "union" _ _) = ("S", 0, ' ')
profile (Node "enum" _ _) = ("E", 4, 's')
profile (Node "FN" _ _) = ("P", 8, ' ')
profile (Node "P" _ _) = ("P", 8, ' ')
profile (Node "bool" _ _) = ("B", 1, 'u')
profile (Node "float" _ _) = ("F", 4, ' ')
profile (Node "double" _ _) = ("F", 8, ' ')
profile (Node "void" _ _) = ("V", 0, ' ')
profile (Node "VARARGS" _ _) = ("VARARGS", 0, ' ')
profile (Node _ sz sg) = ("I", sz, sg)

------------------------------------------------------------------------
-- Comparing

-- | What differs at one position, if anything.
compareOne :: Bool -> Res -> Node -> Maybe (Severity, String, String)
compareOne isRet hs c
  | ccls == "VARARGS" = Just (Accepted, "variadic", "C is variadic; the signature lists fixed parameters")
  | ccls == "V" = if hcls == "V" then Nothing else Just (Critical, "void-return", "C returns void, the binding reads " ++ describeH hs)
  | hcls == "V" = Just (Accepted, "ignores-return", "C returns " ++ describeC c ++ ", the binding discards it")
  | hcls == "P" && ccls == "P" = Nothing
  | ccls == "S" = Just (Critical, "struct-by-value", "C takes the struct by value, the binding passes a pointer")
  | hcls == "P" = Just (Critical, "pointer-vs-scalar", pos "the binding reads a pointer where C returns " "the binding passes a pointer where C takes " ++ describeC c)
  | ccls == "P" = Just (Critical, "pointer-vs-scalar", pos "C returns a pointer, the binding reads " "C takes a pointer, the binding passes " ++ describeH hs)
  | hcls == "F" || ccls == "F" =
      if hcls /= ccls
        then Just (Critical, "float-vs-int", "C uses " ++ describeC c ++ ", the binding " ++ describeH hs ++ "; they travel in different registers")
        else if hsz /= csz
          then Just (Critical, "float-width", "C uses " ++ describeC c ++ ", the binding " ++ describeH hs)
          else Nothing
  | hsz /= csz =
      if isRet
        then if csz > hsz
               then Just (Critical, "return-truncated", "C returns " ++ describeC c ++ ", the binding reads only " ++ show hsz ++ " bytes")
               else Just (Accepted, "narrow-return", "C returns " ++ describeC c ++ ", the binding reads " ++ show hsz ++ " bytes; the upper part is not defined by the ABI")
        else Just (Accepted, "argument-width", "C takes " ++ describeC c ++ ", the binding passes " ++ show hsz ++ " bytes")
  | hcls == "B" || ccls == "B" = if hcls == ccls then Nothing else Just (Accepted, "bool-as-int", "C uses " ++ describeC c ++ ", the binding " ++ describeH hs)
  | ccls == "E" = Just (Accepted, "enum-as-int", "C takes an enum, the binding passes an integer of the same width")
  | hsg /= csg = Just (Accepted, "signedness", "C takes " ++ describeC c ++ ", the binding " ++ describeH hs)
  | otherwise = Nothing
  where
    (hcls, hsz, hsg) = case resCls hs of
      P -> ("P", 8, ' ')
      I -> ("I", resSize hs, resSign hs)
      F -> ("F", resSize hs, ' ')
      B -> ("B", 1, 'u')
      V -> ("V", 0, ' ')
    (ccls, csz, csg) = profile c
    pos ret arg = if isRet then ret else arg
    describeH r = case resCls r of
      P -> "a pointer"
      V -> "no value"
      B -> "a bool"
      F -> show (resSize r) ++ "-byte float"
      I -> (if resSign r == 'u' then "an unsigned " else "a signed ") ++ show (resSize r) ++ "-byte integer"
    describeC (Node k sz sg) = case k of
      "void" -> "nothing"
      "struct" -> "a struct by value"
      "union" -> "a union by value"
      "enum" -> "an enum"
      "FN" -> "a function pointer"
      "P" -> "a pointer"
      "bool" -> "a bool"
      "float" -> "a 4-byte float"
      "double" -> "an 8-byte float"
      _ -> (if sg == 'u' then "an unsigned " else "a signed ") ++ show sz ++ "-byte integer"

-- | The canonical type of the C function in a cast diagnostic:
-- @cast from 'SOURCE' (aka 'CANONICAL') to 'TARGET'@. Clang spells out the expansion only where
-- the spelling differs from the canonical type, so a source without @aka@ is already canonical.
castSource :: String -> Maybe String
castSource msg = do
  r1 <- stripPrefix "cast from '" msg
  (src, r2) <- breakOn "'" r1
  case stripPrefix " (aka '" r2 of
    Just r3 -> fst <$> breakOn "'" r3
    Nothing -> Just src

parseDiags :: FilePath -> String -> [Diag]
parseDiags file = mapMaybe one . lines
  where
    one l = do
      r0 <- stripPrefix (file ++ ":") l
      let (ln, r1) = span isDigit r0
          r2 = drop 1 r1
          (_, r3) = span isDigit r2
      r4 <- stripPrefix ": " r3
      let (kind0, r5) = break (== ':') r4
          kind = if kind0 == "fatal error" then "error" else kind0
      guard (kind `elem` ["warning", "error"])
      return (Diag (read ln) kind (drop 2 r5))

findingsOf :: Probe -> [Diag] -> [Finding]
findingsOf pr ds
  | not (null errors) = [finding (if any ("undeclared identifier" `isInfixOf`) (map dMsg errors) then "undeclared" else "compile-error")
                                 (intercalate "; " (map dMsg errors)) Critical]
  | otherwise = case [dMsg d | d <- ds, dKind d == "warning"] of
      [] -> []   -- no cast warning: the types are the same
      (msg : _) -> case castSource msg of
        Nothing -> [finding "unparsed" ("cannot read the diagnostic: " ++ msg) Critical]
        Just aka -> case cParseFnType aka of
          Nothing -> [finding "unparsed" ("cannot read the C type " ++ aka) Critical]
          Just (ret, ps) -> compareSignature pr ret ps
  where
    errors = [d | d <- ds, dKind d == "error"]
    finding = mkFinding pr

mkFinding :: Probe -> String -> String -> Severity -> Finding
mkFinding pr = \code detail sev ->
  let im = prImport pr
  in Finding (last (words (imCName im))) (imFile im) (imLine im) (imHsName im) code detail sev

compareSignature :: Probe -> Node -> [Node] -> [Finding]
compareSignature pr cret cps =
  arity ++ args ++ rets
  where
    mk = mkFinding pr
    fixed = [c | c <- cps, profile c /= ("VARARGS", 0, ' ')]
    arity = [mk "arity" ("C takes " ++ show (length fixed) ++ " parameters, the binding declares " ++ show (length (prArgs pr))) Critical
            | length fixed /= length (prArgs pr)]
    args = [mk code ("argument " ++ show i ++ ": " ++ detail) sev
           | (i, (h, c)) <- zip [1 :: Int ..] (zip (prArgs pr) fixed)
           , Just (sev, code, detail) <- [compareOne False h c]]
    rets = [mk code ("return: " ++ detail) sev | Just (sev, code, detail) <- [compareOne True (prRet pr) cret]]

------------------------------------------------------------------------
-- The list of accepted mismatches

-- | Lines of the form @C_name reason@; @#@ starts a comment.
loadKnown :: FilePath -> IO (Map.Map String String)
loadKnown path = do
  exists <- doesFileExist path
  if not exists
    then return Map.empty
    else do
      ls <- lines <$> readFile path
      return $ Map.fromList
        [ (name, trim note)
        | l <- ls
        , let t = trim l
        , not (null t)
        , take 1 t /= "#"
        , let (name, note) = break isSpace t
        ]
