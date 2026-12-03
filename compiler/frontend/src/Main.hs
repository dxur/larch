{- | lhc-frontend: run GHC up to desugared Core and write it out as .lhcir.

GHC parses, renames, typechecks and desugars. We then erase types and
coercions and print what is left: lambdas, lets, cases, constructors and
literals. Anything Core contains that lhc has no meaning for (primops, foreign
calls, ...) is printed as an ordinary reference and fails to lower in lhc.

> lhc-frontend --core DIR [--libdir DIR] [-i DIR]... -o OUT.lhcir FILE.hs...
> lhc-frontend --core DIR [-i DIR]... --print-flags   (the GHC flags, for editors)
-}
module Main (main) where

import Control.Monad (forM, forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString qualified as BS
import Data.Char (ord)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath (takeDirectory)
import System.IO
import System.Process (readProcess)

import GHC
import GHC.Core qualified as C
import GHC.Core.Class (classAllSelIds, classTyCon)
import GHC.Core.DataCon (dataConRepArgTys, dataConTag, dataConWorkId, dataConWrapId_maybe)
import GHC.Core.TyCo.Rep (scaledThing)
import GHC.Core.Predicate (isCoVarType)
import GHC.Types.Id (isDataConWorkId_maybe, realIdUnfolding)
import GHC.Types.Literal (Literal (..))
import GHC.Types.Name (nameModule_maybe, nameOccName)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Unique (getUnique)
import GHC.Types.Var (Var, isCoVar, isTyVar, varName)
import GHC.Unit.Module.ModGuts (ModGuts (..))
import GHC.Utils.Outputable (showPprUnsafe)

data Opts = Opts
    { oCore :: Maybe FilePath
    , oLibDir :: Maybe FilePath
    , oOut :: Maybe FilePath
    , oIncludes :: [FilePath]
    , oPrintFlags :: Bool
    , oFiles :: [FilePath]
    }

parseArgs :: [String] -> Opts -> Either String Opts
parseArgs [] o = Right o
parseArgs ("--core" : d : r) o = parseArgs r o{oCore = Just d}
parseArgs ("--libdir" : d : r) o = parseArgs r o{oLibDir = Just d}
parseArgs ("-o" : f : r) o = parseArgs r o{oOut = Just f}
parseArgs ("-i" : d : r) o = parseArgs r o{oIncludes = oIncludes o ++ [d]}
parseArgs ("--print-flags" : r) o = parseArgs r o{oPrintFlags = True}
parseArgs (a@('-' : _) : _) _ = Left ("unknown option " ++ a)
parseArgs (f : r) o = parseArgs r o{oFiles = oFiles o ++ [f]}

die' :: String -> IO a
die' m = hPutStrLn stderr ("lhc-frontend: " ++ m) >> exitFailure

main :: IO ()
main = do
    args <- getArgs
    o <- either die' pure (parseArgs args (Opts Nothing Nothing Nothing [] False []))
    core <- maybe (die' "--core DIR is required") pure (oCore o)
    when (oPrintFlags o) $ do
        -- For editors (HLS via larch-analyzer): the same language, no codegen.
        mapM_ putStrLn (languageFlags core (oIncludes o))
        exitSuccess
    out <- maybe (die' "-o OUT is required") pure (oOut o)
    when (null (oFiles o)) (die' "no input files")
    libdir <- maybe (takeWhile (/= '\n') <$> readProcess "ghc" ["--print-libdir"] "") pure (oLibDir o)
    let flags =
            languageFlags core (oIncludes o ++ map takeDirectory (oFiles o))
                ++ ["-fno-code", "-dno-typeable-binds"]
    mods <- runGhc (Just libdir) $ do
        dflags0 <- getSessionDynFlags
        logger <- getLogger
        (dflags, rest, _) <- parseDynamicFlags logger dflags0 (map noLoc flags)
        unless (null rest) $ liftIO (die' ("unrecognised GHC flags: " ++ unwords (map unLoc rest)))
        _ <- setSessionDynFlags dflags{ghcLink = NoLink}
        targets <- forM (oFiles o) $ \f -> guessTarget f Nothing Nothing
        setTargets targets
        ok <- load LoadAllTargets
        when (failed ok) (liftIO exitFailure)
        graph <- getModuleGraph
        forM (mgModSummaries graph) $ \ms -> do
            p <- parseModule ms
            t <- typecheckModule p
            d <- desugarModule t
            pure (ms, coreModule d)
    h <- openFile out WriteMode
    hSetEncoding h utf8
    forM_ mods $ \(ms, guts) -> hPutStrLn h (emitModule ms guts)
    hClose h

{- | The language lhc compiles: GHC2024 on the core library instead of
@base@, with literals, @if@ and do-notation rebound to it. Shared with
editors through @--print-flags@.
-}
languageFlags :: FilePath -> [FilePath] -> [String]
languageFlags core dirs =
    [ "-package-env=-"
    , "-no-user-package-db"
    , "-hide-all-packages"
    , "-package=ghc-prim"
    , "-package=ghc-bignum"
    , "-XGHC2024"
    , "-XRebindableSyntax"
    , "-XImplicitPrelude"
    , "-XNamedDefaults" -- the core library declares `default Num (Int)`
    , "-main-is"
    , "Lhc.NoMain.main" -- main is lhc's IO (Lhc.Core.IO), not GHC's
    ]
        ++ ["-i" ++ d | d <- core : dirs]

-- Emitting -----------------------------------------------------------------

emitModule :: ModSummary -> ModGuts -> String
emitModule ms guts =
    sexp
        ( "module"
            : str (moduleNameString (ms_mod_name ms))
            : [bind b e | C.NonRec b e <- binds]
                ++ [bind b e | C.Rec bs <- binds, (b, e) <- bs]
                ++ concatMap implicit (mg_tcs guts)
        )
  where
    binds = mg_binds guts
    bind b e = sexp ["bind", str (nameOf b), expr e]

-- | Code GHC keeps implicit: constructor wrappers and class method selectors.
implicit :: TyCon -> [String]
implicit tc = wrappers ++ selectors
  where
    wrappers =
        [ sexp ["bind", str (nameOf w), expr u]
        | dc <- tyConDataCons tc
        , Just w <- [dataConWrapId_maybe dc]
        , Just u <- [C.maybeUnfoldingTemplate (realIdUnfolding w)]
        ]
    selectors = case tyConClass_maybe tc of
        Nothing -> []
        Just cls
            | isNewTyCon (classTyCon cls) -> [sexp ["bind", str (nameOf s), sexp ["lam", sexp [str "d"], var "d"]] | s <- classAllSelIds cls]
            | otherwise ->
                let dc = case tyConDataCons (classTyCon cls) of
                        [c] -> c
                        _ -> error "class tycon with /= 1 constructor"
                    n = conArity dc
                    fs = ["f" ++ show i | i <- [0 .. n - 1]]
                 in [ sexp
                        [ "bind"
                        , str (nameOf s)
                        , sexp ["lam", sexp [str "d"], sexp ["case", var "d", str "d'", sexp ["alt", conRef dc, sexp (map str fs), var (fs !! i)]]]
                        ]
                    | (i, s) <- zip [0 ..] (classAllSelIds cls)
                    ]

expr :: C.CoreExpr -> String
expr = \case
    C.Var v
        | Just dc <- isDataConWorkId_maybe v -> conRef dc
        | otherwise -> var (nameOf v)
    C.Lit l -> lit l
    e@C.App{} -> case C.collectArgs e of
        (f, as) -> case [a | a <- as, not (C.isTyCoArg a)] of
            [] -> expr f
            vs -> sexp ("app" : expr f : map expr vs)
    e@C.Lam{} -> case C.collectBinders e of
        (bs, body) -> case filter isValueVar bs of
            [] -> expr body
            vs -> sexp ["lam", sexp (map (str . nameOf) vs), expr body]
    C.Let (C.NonRec b rhs) body
        | isValueVar b -> sexp ["let", str (nameOf b), expr rhs, expr body]
        | otherwise -> expr body
    C.Let (C.Rec bs) body -> sexp ["letrec", sexp [sexp [str (nameOf b), expr rhs] | (b, rhs) <- bs], expr body]
    C.Case scrut b _ alts -> sexp ("case" : expr scrut : str (nameOf b) : map alt alts)
    C.Cast e _ -> expr e
    C.Tick _ e -> expr e
    C.Type _ -> sexp ["erased"]
    C.Coercion _ -> sexp ["erased"]
  where
    alt (C.Alt con bs rhs) =
        let pat = case con of
                C.DataAlt dc -> conRef dc
                C.LitAlt l -> lit l
                C.DEFAULT -> "default"
         in sexp ["alt", pat, sexp (map (str . nameOf) (filter isValueVar bs)), expr rhs]

isValueVar :: Var -> Bool
isValueVar v = not (isTyVar v || isCoVar v)

conRef :: DataCon -> String
conRef dc = sexp ["con", str (nameOf (dataConWorkId dc)), show (dataConTag dc), show (conArity dc)]

-- | Value arity of a constructor's worker (coercion arguments are erased).
conArity :: DataCon -> Int
conArity dc = length [t | t <- map scaledThing (dataConRepArgTys dc), not (isCoVarType t)]

lit :: Literal -> String
lit = \case
    LitChar c -> sexp ["lit", "char", show (ord c)]
    LitNumber _ n -> sexp ["lit", "int", str (show n)]
    LitString bs -> sexp ["lit", "str", strBytes (BS.unpack bs)]
    LitDouble r -> sexp ["lit", "double", str (show (fromRational r :: Double))]
    LitFloat r -> sexp ["lit", "double", str (show (fromRational r :: Double))]
    l -> sexp ["lit", "unsupported", str (showPprUnsafe l)]

{- | Globally unique, stable names: @Module.occ@ for external names (so
references match across modules), @occ_unique@ for local ones.
-}
nameOf :: Var -> String
nameOf v
    | isExternalName n, Just m <- nameModule_maybe n = moduleNameString (moduleName m) ++ "." ++ occ
    | otherwise = occ ++ "_" ++ show (getUnique v)
  where
    n = varName v
    occ = occNameString (nameOccName n)

var :: String -> String
var n = sexp ["var", str n]

sexp :: [String] -> String
sexp xs = "(" ++ unwords xs ++ ")"

str :: String -> String
str = strBytes . concatMap encodeUtf8 . map ord

strBytes :: (Integral a) => [a] -> String
strBytes bs = "\"" ++ concatMap esc (map fromIntegral bs) ++ "\""
  where
    esc :: Int -> String
    esc b
        | b == 34 = "\\\""
        | b == 92 = "\\\\"
        | b >= 32 && b < 127 = [toEnum b]
        | otherwise = "\\x" ++ hex2 b
    hex2 b = [digits !! (b `div` 16), digits !! (b `mod` 16)]
    digits = "0123456789abcdef"

encodeUtf8 :: Int -> [Int]
encodeUtf8 c
    | c < 0x80 = [c]
    | c < 0x800 = [0xc0 + c `div` 64, 0x80 + c `mod` 64]
    | c < 0x10000 = [0xe0 + c `div` 4096, 0x80 + (c `div` 64) `mod` 64, 0x80 + c `mod` 64]
    | otherwise = [0xf0 + c `div` 262144, 0x80 + (c `div` 4096) `mod` 64, 0x80 + (c `div` 64) `mod` 64, 0x80 + c `mod` 64]
