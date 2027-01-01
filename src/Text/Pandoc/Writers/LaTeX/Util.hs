{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{- |
   Module      : Text.Pandoc.Writers.LaTeX.Util
   Copyright   : Copyright (C) 2006-2024 John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable
-}
module Text.Pandoc.Writers.LaTeX.Util (
    stringToLaTeX
  , StringContext(..)
  , toLabel
  , inCmd
  , wrapDiv
  , hypertarget
  , labelFor
  , markLabel
  , headingAlias
  , resolveHeadingLabels
  , getListingsLanguage
  , mbBraced
  , withExternalNotes
  , getAccumulatedNotes
  )
where

import Control.Applicative ((<|>))
import Control.Monad (when)
import Text.Pandoc.Class (PandocMonad, toLang)
import Text.Pandoc.Options (WriterOptions(..), isEnabled)
import Text.Pandoc.Writers.LaTeX.Types (LW, WriterState(..), HeadingLabels(..))
import Text.Pandoc.Writers.LaTeX.Lang (toBabel)
import Text.Pandoc.Writers.LaTeX.Notes (notesToLaTeX)
import Text.Pandoc.Highlighting (toListingsLanguage)
import Text.DocLayout
import Text.Pandoc.Definition
import Text.Pandoc.ImageSize (showFl)
import Control.Monad.State.Strict
  (State, StateT, evalState, evalStateT, execState, get, gets, lift, modify, put)
import Data.Data (Data, Typeable, cast, gmapM, showConstr, toConstr)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Text.Pandoc.Extensions (Extension(Ext_smart))
import Data.Char (isLetter, isSpace, isDigit, isAscii, ord, isAlphaNum)
import Numeric (showHex)
import Text.Pandoc.Shared (safeRead)
import qualified Data.Text.Normalize as Normalize
import Data.List (uncons)

data StringContext = TextString
                   | URLString
                   | CodeString
                   deriving (Eq)

-- escape things as needed for LaTeX
stringToLaTeX :: PandocMonad m => StringContext -> Text -> LW m Text
stringToLaTeX context zs = do
  opts <- gets stOptions
  when (T.any (== '\x200c') zs) $
    modify (\s -> s { stZwnj = True })
  return $ T.pack $
    foldr (go opts context) mempty $ T.unpack $
    if writerPreferAscii opts
       then Normalize.normalize Normalize.NFD zs
       else zs
 where
  go :: WriterOptions -> StringContext -> Char -> String -> String
  go opts ctx x xs   =
    let ligatures = isEnabled Ext_smart opts && ctx == TextString
        isUrl = ctx == URLString
        mbAccentCmd =
          if writerPreferAscii opts && ctx == TextString
             then uncons xs >>= \(c,_) -> lookupAccent c
             else Nothing
        emits s =
          case mbAccentCmd of
               Just cmd ->
                 cmd <> "{" <> s <> "}" <> drop 1 xs -- drop combining accent
               Nothing  -> s <> xs
        emitc c =
          case mbAccentCmd of
               Just cmd ->
                 cmd <> "{" <> [c] <> "}" <> drop 1 xs -- drop combining accent
               Nothing  -> c : xs
        emitcseq cs =
          case xs of
            c:_ | isLetter c
                , ctx == TextString
                             -> cs <> " " <> xs
                | isSpace c  -> cs <> "{}" <> xs
                | ctx == TextString
                             -> cs <> xs
            _ -> cs <> "{}" <> xs
        emitquote cs =
          case xs of
            '`':_  -> cs <> "\\," <> xs -- add thin space
            '\'':_ -> cs <> "\\," <> xs -- add thin space
            _      -> cs <> xs
    in case x of
         _ | isUrl ->
           case x of
             '\\' -> emitc '/' -- NB / works as path sep even on Windows
             '#' -> emits "\\#" -- #9014
             '%' -> emits "\\%" -- #9014
             '{' -> emits "\\%7B"
             '}' -> emits "\\%7D"
             '|' -> emits "\\%7C"
             '^' -> emits "\\%5E"
             '[' -> emits "\\%5B"
             ']' -> emits "\\%5D"
             '`' -> emits "\\%60"
             _ -> emitc x
         '{' -> emits "\\{"
         '}' -> emits "\\}"
         '?' | ligatures ->  -- avoid ?` ligature
           case xs of
             '`':_ -> emits "?{\\kern0pt}" -- se #10610
             _     -> emitc x
         '!' | ligatures ->  -- avoid !` ligature
           case xs of
             '`':_ -> emits "!{\\kern0pt}"
             _     -> emitc x
         '`' | ctx == CodeString -> emitcseq "\\textasciigrave"
         '$' -> emits "\\$"
         '%' -> emits "\\%"
         '&' -> emits "\\&"
         '_' -> emits "\\_"
         '#' -> emits "\\#"
         '-' -> case xs of
                     -- prevent adjacent hyphens from forming ligatures
                     ('-':_) -> emits "-\\/"
                     _       -> emitc '-'
         '~' -> emitcseq "\\textasciitilde"
         '^' -> emits "\\^{}"
         '\\' -> emitcseq "\\textbackslash"
         '|'  -> emitcseq "\\textbar"
         '<'  -> emitcseq "\\textless"
         '>'  -> emitcseq "\\textgreater"
         '['  -> emits "{[}"  -- to avoid interpretation as
         ']'  -> emits "{]}"  -- optional arguments
         '\'' -> emitcseq "\\textquotesingle"
         '\160' -> emits "~"
         '\x00AD' -> emits "\\-"  -- shy hyphen
         '\x200B' -> emits "\\hspace{0pt}"  -- zero-width space
         '\x202F' -> emits "\\,"
         '\x2026' | ligatures -> emitcseq "\\ldots"
         '\x2018' | ligatures -> emitquote "`"
         '\x2019' | ligatures -> emitquote "'"
         '\x201C' | ligatures -> emitquote "``"
         '\x201D' | ligatures -> emitquote "''"
         '\x2014' | ligatures -> emits "---"
         '\x2013' | ligatures -> emits "--"
         _ | writerPreferAscii opts
             -> case x of
                  'ı' -> emitcseq "\\i"
                  'ȷ' -> emitcseq "\\j"
                  'å' -> emitcseq "\\aa"
                  'Å' -> emitcseq "\\AA"
                  'ß' -> emitcseq "\\ss"
                  'ø' -> emitcseq "\\o"
                  'Ø' -> emitcseq "\\O"
                  'Ł' -> emitcseq "\\L"
                  'ł' -> emitcseq "\\l"
                  'æ' -> emitcseq "\\ae"
                  'Æ' -> emitcseq "\\AE"
                  'œ' -> emitcseq "\\oe"
                  'Œ' -> emitcseq "\\OE"
                  '£' -> emitcseq "\\pounds"
                  '€' -> emitcseq "\\euro"
                  '©' -> emitcseq "\\copyright"
                  _   -> emitc x
           | otherwise -> emitc x

lookupAccent :: Char -> Maybe String
lookupAccent '\779'  = Just "\\H"
lookupAccent '\768'  = Just "\\`"
lookupAccent '\769'  = Just "\\'"
lookupAccent '\770'  = Just "\\^"
lookupAccent '\771'  = Just "\\~"
lookupAccent '\776'  = Just "\\\""
lookupAccent '\775'  = Just "\\."
lookupAccent '\772'  = Just "\\="
lookupAccent '\781'  = Just "\\|"
lookupAccent '\817'  = Just "\\b"
lookupAccent '\807'  = Just "\\c"
lookupAccent '\783'  = Just "\\G"
lookupAccent '\777'  = Just "\\h"
lookupAccent '\803'  = Just "\\d"
lookupAccent '\785'  = Just "\\f"
lookupAccent '\778'  = Just "\\r"
lookupAccent '\865'  = Just "\\t"
lookupAccent '\782'  = Just "\\U"
lookupAccent '\780'  = Just "\\v"
lookupAccent '\774'  = Just "\\u"
lookupAccent '\808'  = Just "\\k"
lookupAccent '\8413' = Just "\\textcircled"
lookupAccent _       = Nothing

toLabel :: PandocMonad m => Text -> LW m Text
toLabel z = go `fmap` stringToLaTeX URLString z
 where
   go = T.concatMap $ \x -> case x of
     _ | (isLetter x || isDigit x) && isAscii x -> T.singleton x
       | T.any (== x) "_-+=:;." -> T.singleton x
       | otherwise -> T.pack $ "ux" <> showHex (ord x) ""

-- | Puts contents into LaTeX command.
inCmd :: Text -> Doc Text -> Doc Text
inCmd cmd contents = char '\\' <> literal cmd <> braces contents

mapAlignment :: Text -> Text
mapAlignment a = case a of
                   "top" -> "T"
                   "top-baseline" -> "t"
                   "bottom" -> "b"
                   "center" -> "c"
                   _ -> a

wrapDiv :: PandocMonad m => Attr -> Doc Text -> LW m (Doc Text)
wrapDiv (_,classes,kvs) t = do
  beamer <- gets stBeamer
  let align dir txt = inCmd "begin" dir $$ txt $$ inCmd "end" dir
  lang <- toLang $ lookup "lang" kvs
  let wrapColumns = if beamer && "columns" `elem` classes
                    then \contents ->
                           let valign = maybe "T" mapAlignment (lookup "align" kvs)
                               totalwidth = maybe [] (\x -> ["totalwidth=" <> x])
                                 (lookup "totalwidth" kvs)
                               onlytextwidth = filter ("onlytextwidth" ==) classes
                               options = text $ T.unpack $ T.intercalate "," $
                                 valign : totalwidth ++ onlytextwidth
                           in inCmd "begin" "columns" <> brackets options
                              $$ contents
                              $$ inCmd "end" "columns"
                    else id
      wrapColumn  = if beamer && "column" `elem` classes
                    then \contents ->
                           let valign =
                                 maybe ""
                                 (brackets . text . T.unpack . mapAlignment)
                                 (lookup "align" kvs)
                               w = maybe "0.48" fromPct (lookup "width" kvs)
                           in  inCmd "begin" "column" <>
                               valign <>
                               braces (literal w <> "\\linewidth")
                               $$ contents
                               $$ inCmd "end" "column"
                    else id
      fromPct xs =
        case T.unsnoc xs of
          Just (ds, '%') -> case safeRead ds of
                              Just digits -> showFl (digits / 100 :: Double)
                              Nothing -> xs
          _              -> xs
      wrapDir = case lookup "dir" kvs of
                  Just "rtl" -> align "RTL"
                  Just "ltr" -> align "LTR"
                  _          -> id
      wrapLang txt = case lang >>= toBabel of
                       Just l -> inCmd "begin" "otherlanguage"
                                            <> (braces (literal l))
                                       $$ blankline <> txt <> blankline
                                       $$ inCmd "end" "otherlanguage"
                       Nothing  -> txt
  return $ wrapColumns . wrapColumn . wrapDir . wrapLang $ t

hypertarget :: PandocMonad m => Text -> LW m (Doc Text)
hypertarget "" = return mempty
hypertarget ident = do
  inHeading <- gets stInHeading
  headingLabels <- gets stHeadingLabels
  let target ref = text "\\protect\\hypertarget" <> braces (literal ref) <> "{}"
  case headingLabels of
    CollectHeadingLabels refs -> do
      ref <- toLabel ident
      if ref `elem` refs
         then return empty
         else do
           modify $ \st -> st{ stHeadingLabels =
                                CollectHeadingLabels (ref : refs) }
           return $ target ref
    SuppressHeadingLabels -> return empty
    NoHeadingLabels
      | inHeading -> target <$> toLabel ident -- see #9209
      | otherwise -> do
        label <- labelFor ident
        return $ text "\\protect\\phantomsection" <> label

labelFor :: PandocMonad m => Text -> LW m (Doc Text)
labelFor ""    = return empty
labelFor ident = do
  ref <- toLabel ident
  return $ markLabel ref (labelCommand ref)

labelCommand :: Text -> Doc Text
labelCommand ref = text "\\label" <> braces (literal ref)

-- Use DocLayout's link annotations to carry label names through template
-- expansion. Plain rendering ignores the annotations. Raw TeX and code
-- never acquire them, even when they contain a literal \label command.
markLabel :: Text -> Doc Text -> Doc Text
markLabel ref = Linked ("pandoc-label:" <> ref)

headingAlias :: Text -> Doc Text
headingAlias ref = Linked ("pandoc-alias:" <> ref) (labelCommand ref)

-- Only labels in the expanded document count. Keep ordinary labels in
-- either order, and the first remaining alias for each normalized name.
resolveHeadingLabels :: Doc Text -> Doc Text
resolveHeadingLabels doc = evalState (walkLabels keep emit doc) reserved
 where
  reserved :: Set.Set Text
  reserved = execState (walkLabels collect keep doc) Set.empty

  keep :: Text -> State (Set.Set Text) Bool
  keep _ = return True

  collect :: Text -> State (Set.Set Text) Bool
  collect ref = modify (Set.insert ref) >> return True

  emit :: Text -> State (Set.Set Text) Bool
  emit ref = do
    taken <- gets (Set.member ref)
    if taken
       then return False
       else modify (Set.insert ref) >> return True

  walkLabels :: forall m. Monad m
             => (Text -> m Bool)
             -> (Text -> m Bool)
             -> Doc Text -> m (Doc Text)
  walkLabels ordinary alias = go
   where
    go :: Doc Text -> m (Doc Text)
    go (Linked key d)
      | Just ref <- T.stripPrefix "pandoc-label:" key = do
          keepIt <- ordinary ref
          return $ if keepIt then d else empty
      | Just ref <- T.stripPrefix "pandoc-alias:" key = do
          keepIt <- alias ref
          return $ if keepIt then d else empty
      | otherwise = Linked key <$> go d
    go (Concat a b) = (<>) <$> go a <*> go b
    go (Prefixed p d) = Prefixed p <$> go d
    go (BeforeNonBlank d) = BeforeNonBlank <$> go d
    go (Flush d) = Flush <$> go d
    go (Styled style d) = Styled style <$> go d
    go (Block w ls) = Block w <$> mapM walkAttributed ls
    go (CookedText _ a) = do
      a' <- walkAttributed a
      return $ CookedText (realLength a') a'
    go d = return d

    -- Aligned template blocks (/left, /center, /right) pre-render inner docs
    -- into Attributed runs whose internal Attr nodes still carry Link labels.
    walkAttributed :: Attributed Text -> m (Attributed Text)
    walkAttributed = goData
     where
      goData :: Data d => d -> m d
      goData x
        | showConstr (toConstr x) == "Attr" =
            evalStateT (gmapM stepAttr x) Nothing
        | otherwise = gmapM goData x

      stepAttr :: Typeable d => d -> StateT (Maybe Text) m d
      stepAttr field
        | Just (ml :: Maybe Text) <- cast field = do
            put ml
            return field
        | Just (_ :: Text) <- cast field = do
            ml <- get
            keepIt <- case ml of
              Just key
                | Just ref <- T.stripPrefix "pandoc-label:" key ->
                    lift $ ordinary ref
                | Just ref <- T.stripPrefix "pandoc-alias:" key ->
                    lift $ alias ref
              _ -> return True
            return $
              if keepIt
                 then field
                 else fromMaybe field (cast ("" :: Text))
        | otherwise = return field

-- Determine listings language from list of class attributes.
getListingsLanguage :: [Text] -> Maybe Text
getListingsLanguage xs
  = foldr ((<|>) . toListingsLanguage) Nothing xs

mbBraced :: Text -> Text
mbBraced x = if not (T.all isAlphaNum x)
                then "{" <> x <> "}"
                else x

withExternalNotes :: PandocMonad m
                  => LW m a
                  -> LW m a
withExternalNotes p = do
  oldExternalNotes <- gets stExternalNotes
  modify $ \st -> st{ stExternalNotes = True }
  res <- p
  modify $ \st -> st{ stExternalNotes = oldExternalNotes }
  return res

getAccumulatedNotes :: PandocMonad m
                    => LW m (Doc Text)
getAccumulatedNotes = do
  res <- notesToLaTeX <$> gets stNotes
  modify $ \st -> st{ stNotes = [] }
  return res
