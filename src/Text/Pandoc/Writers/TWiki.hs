{-# LANGUAGE OverloadedStrings #-}
{- |
   Module      : Text.Pandoc.Writers.TWiki
   License     : GNU GPL, version 2 or above
   Stability   : alpha
   Portability : portable

Conversion of 'Pandoc' documents to TWiki markup.
-}
module Text.Pandoc.Writers.TWiki (writeTWiki) where

import Control.Monad (forM_, unless)
import Control.Monad.Reader (ReaderT, asks, local, runReaderT)
import Control.Monad.State.Strict (StateT, evalStateT, gets, modify)
import Data.Char (isAlphaNum, isDigit, isLetter, isLower, isSpace, isUpper, ord)
import Data.Default (Default (..))
import Data.Text (Text)
import qualified Data.Text as T
import Text.DocLayout (literal, render)
import Text.Pandoc.Class.PandocMonad (PandocMonad, report)
import Text.Pandoc.Definition
import Text.Pandoc.Logging (LogMessage (..))
import Text.Pandoc.Options (WrapOption (..), WriterOptions (..))
import Text.Pandoc.Shared (blocksToInlines, figureDiv, linesToPara,
                           stringifyInlines, trimr)
import Text.Pandoc.Templates (renderTemplate)
import Text.Pandoc.URI (escapeURI)
import Text.Pandoc.Walk (walkM)
import Text.Pandoc.Writers.HTML (writeHtml5String)
import Text.Pandoc.Writers.Math (texMathToInlines)
import Text.Pandoc.Writers.Shared (defField, metaToContext, toLegacyTable)
import Text.Pandoc.XML (escapeStringForXML)

data WriterEnvironment = WriterEnvironment
  { listDepth :: Int
  , noNewlines :: Bool
  , useHtmlInlines :: Bool
  }

instance Default WriterEnvironment where
  def = WriterEnvironment 0 False False

data WriterState = WriterState
  { notes :: [[Block]]
  , noteCount :: Int
  }

instance Default WriterState where
  def = WriterState [] 0

type TWiki m = ReaderT WriterEnvironment (StateT WriterState m)

-- | Convert a Pandoc document to TWiki markup.
writeTWiki :: PandocMonad m => WriterOptions -> Pandoc -> m Text
writeTWiki opts document =
  evalStateT (runReaderT (pandocToTWiki opts document) def) def

pandocToTWiki :: PandocMonad m => WriterOptions -> Pandoc -> TWiki m Text
pandocToTWiki opts (Pandoc meta blocks) = do
  metadata <- case writerTemplate opts of
    Nothing -> pure mempty
    Just _ -> metaToContext opts
      (fmap (literal . trimr) . blocksToTWiki opts)
      (fmap (literal . trimr) . inlinesToTWiki opts)
      meta
  body <- blocksToTWiki opts blocks
  haveNotes <- not . null <$> gets notes
  footnotes <- if haveNotes then renderNotes opts else pure ""
  let body' = body <> if haveNotes then "\n" <> footnotes else ""
  let context = defField "body" body'
              $ defField "toc" (writerTableOfContents opts)
              $ defField "toc-depth" (T.pack $ show $ writerTOCDepth opts) metadata
  pure $ case writerTemplate opts of
    Nothing  -> body'
    Just tpl -> render Nothing $ renderTemplate tpl context

renderNotes :: PandocMonad m => WriterOptions -> TWiki m Text
renderNotes opts = do
  initial <- reverse <$> gets notes
  rendered <- renderFrom 1 initial []
  pure $ "<literal>\n<hr />\n<ol>\n" <> rendered <> "</ol>\n</literal>\n"
 where
  renderFrom n [] rendered = do
    remaining <- drop (n - 1) . reverse <$> gets notes
    if null remaining
       then pure $ T.concat $ reverse rendered
       else renderFrom n remaining rendered
  renderFrom n (blocks : remaining) rendered = do
    contents <- htmlFragment opts blocks
    let num = T.pack (show n)
    let prefix = escapeAttribute (writerIdentifierPrefix opts)
    let entry = "<li id=\"" <> prefix <> "pandoc-note-" <> num <> "\">\n" <>
                contents <> "\n<a href=\"#" <> prefix <> "pandoc-note-ref-" <>
                num <> "\">&#8617;</a>\n</li>\n"
    renderFrom (n + 1) remaining (entry : rendered)

blocksToTWiki :: PandocMonad m => WriterOptions -> [Block] -> TWiki m Text
blocksToTWiki opts = fmap (T.intercalate "\n") . mapM (blockToTWiki opts)

blockToTWiki :: PandocMonad m => WriterOptions -> Block -> TWiki m Text
blockToTWiki opts (Plain ils) =
  protectBlockStarts <$> inlinesToTWiki opts ils
blockToTWiki opts (Para ils) =
  (<> "\n") . protectBlockStarts <$> inlinesToTWiki opts ils
blockToTWiki opts (LineBlock lns) =
  blockToTWiki opts (linesToPara lns)
blockToTWiki opts (Div attr blocks)
  | attr == nullAttr = blocksToTWiki opts blocks
  | otherwise = do
      attrs <- htmlAttrs opts [] attr
      contents <- blocksToTWiki opts blocks
      pure $ "<div" <> attrs <> ">\n" <> contents <> "\n</div>\n"
blockToTWiki opts (Figure attr caption blocks) =
  blockToTWiki opts (figureDiv attr caption blocks)
blockToTWiki _ b@(RawBlock format contents)
  | format == Format "twiki" || format == Format "html" = pure contents
  | otherwise = "" <$ report (BlockNotRendered b)
blockToTWiki _ HorizontalRule = pure "\n---\n"
blockToTWiki opts (Header level (ident, classes, _) ils) = do
  let level' = max 1 (min 6 level)
  unless (level == level') $
    report $ UnusualConversion "TWiki headings are limited to levels 1 through 6."
  contents <- local (\s -> s{ noNewlines = True }) $ inlinesToTWiki opts ils
  let anchor = if T.null ident then "" else
                 "<a id=\"" <>
                 escapeAttribute (writerIdentifierPrefix opts <> ident) <> "\"></a>"
  let unlisted = if "unnumbered" `elem` classes then "!!" else ""
  pure $ "---" <> T.replicate level' "+" <> unlisted <> " " <>
         anchor <> contents <> "\n"
blockToTWiki opts (CodeBlock attr contents) = do
  attrs <- htmlAttrs opts [] attr
  let unsafe = "%" `T.isInfixOf` contents ||
               "</verbatim" `T.isInfixOf` T.toLower contents ||
               "\n" `T.isPrefixOf` contents || "\n" `T.isSuffixOf` contents
  pure $ if unsafe
            then "<pre" <> attrs <> ">" <> escapeAttribute contents <> "</pre>\n"
            else "<verbatim" <> attrs <> ">\n" <> contents <> "\n</verbatim>\n"
blockToTWiki opts (BlockQuote blocks) = do
  contents <- blocksToTWiki opts blocks
  pure $ "<blockquote>\n" <> T.stripEnd contents <> "\n</blockquote>\n"
blockToTWiki opts b@(BulletList items)
  | not (null items) && all simpleListItem items =
      listToTWiki opts "* " items
  | otherwise = htmlBlock opts b
blockToTWiki opts b@(OrderedList attrs items)
  | Just marker <- orderedMarker attrs
  , not (null items), all simpleListItem items =
      listToTWiki opts marker items
  | otherwise = htmlBlock opts b
blockToTWiki opts b@(DefinitionList items)
  | not (null items) && all simpleDefinition items = do
      depth <- asks listDepth
      rendered <- local (\s -> s{ listDepth = depth + 1, noNewlines = True }) $
        fmap concat $ mapM (definitionToTWiki opts) items
      pure $ T.intercalate "\n" rendered <> if depth == 0 then "\n" else ""
  | otherwise = htmlBlock opts b
blockToTWiki opts b@(Table attr caption specs head' bodies foot)
  | simpleTable attr caption specs head' bodies foot = do
      let (caption', aligns, _, headers, rows) =
            toLegacyTable caption specs head' bodies foot
      captionText <- inlinesToTWiki opts caption'
      headerCells <- mapM (tableCell opts True) (zip aligns headers)
      bodyRows <- mapM (mapM (tableCell opts False) . zip aligns) rows
      let row cells = "|" <> T.intercalate "|" cells <> "|\n"
      pure $ (if null caption' then "" else protectBlockStarts captionText <> "\n\n") <>
             (if null headers then "" else row headerCells) <>
             T.concat (map row bodyRows)
  | otherwise = htmlBlock opts b

simpleTable :: Attr -> Caption -> [ColSpec] -> TableHead -> [TableBody]
            -> TableFoot -> Bool
simpleTable attr (Caption _ caption) specs (TableHead headAttr headers)
            bodies (TableFoot footAttr foot) =
  attr == nullAttr && headAttr == nullAttr && footAttr == nullAttr &&
  all ((== ColWidthDefault) . snd) specs && length caption <= 1 &&
  length headers <= 1 && length bodies <= 1 && null foot &&
  all simpleHeader headers && all simpleBody bodies &&
  (not (null headers) || any hasRows bodies)
 where
  hasRows (TableBody _ _ _ rows) = not (null rows)
  simpleBody (TableBody bodyAttr (RowHeadColumns n) heads rows) =
    bodyAttr == nullAttr && n == 0 && null heads && all simpleRow rows
  simpleHeader row@(Row _ cells) =
    simpleRow row && all (not . emptyCell) cells
  emptyCell (Cell _ _ _ _ blocks) = all emptyBlock blocks
  emptyBlock (Plain ils) = null ils
  emptyBlock (Para ils) = null ils
  emptyBlock (LineBlock lns) = null lns || all null lns
  emptyBlock _ = False
  simpleRow (Row rowAttr cells) =
    rowAttr == nullAttr && not (null cells) && all simpleCell cells
  simpleCell (Cell cellAttr alignment (RowSpan r) (ColSpan c) blocks) =
    cellAttr == nullAttr && alignment == AlignDefault &&
    r == 1 && c == 1 && case blocks of
      [] -> True
      [block] -> simpleBlock block
      _ -> False
  simpleBlock Plain{} = True
  simpleBlock Para{} = True
  simpleBlock LineBlock{} = True
  simpleBlock _ = False

tableCell :: PandocMonad m
          => WriterOptions -> Bool -> (Alignment, [Block]) -> TWiki m Text
tableCell opts header (alignment, blocks) = do
  contents <- local (\s -> s{ noNewlines = True, useHtmlInlines = True }) $
    inlinesToTWiki opts (blocksToInlines blocks)
  let left = if alignment `elem` [AlignRight, AlignCenter] then "  " else " "
  let right = if alignment == AlignCenter then "  " else " "
  let contents' = T.replace "|" "&#124;" contents
  pure $ left <> (if header then "*" <> contents' <> "*" else contents') <> right

orderedMarker :: ListAttributes -> Maybe Text
orderedMarker (1, style, delim)
  | delim `elem` [DefaultDelim, Period] =
    case style of
      DefaultStyle -> Just "1. "
      Decimal      -> Just "1. "
      LowerRoman   -> Just "i. "
      UpperRoman   -> Just "I. "
      LowerAlpha   -> Just "a. "
      UpperAlpha   -> Just "A. "
      _            -> Nothing
orderedMarker _ = Nothing

simpleListItem :: [Block] -> Bool
simpleListItem (Plain ils : rest) = not (null ils) && all simpleList rest
simpleListItem (Para ils : rest) = not (null ils) && all simpleList rest
simpleListItem _ = False

simpleList :: Block -> Bool
simpleList (BulletList items) = not (null items) && all simpleListItem items
simpleList (OrderedList attrs items) =
  orderedMarker attrs /= Nothing && not (null items) && all simpleListItem items
simpleList (DefinitionList items) =
  not (null items) && all simpleDefinition items
simpleList _ = False

simpleDefinition :: ([Inline], [[Block]]) -> Bool
simpleDefinition (term, [definition]) =
  not (null term) && simpleListItem definition
simpleDefinition _ = False

listToTWiki :: PandocMonad m
            => WriterOptions -> Text -> [[Block]] -> TWiki m Text
listToTWiki opts marker items = do
  depth <- asks listDepth
  rendered <- local (\s -> s{ listDepth = depth + 1, noNewlines = True }) $
    mapM (listItemToTWiki opts marker) items
  pure $ T.intercalate "\n" rendered <> if depth == 0 then "\n" else ""

listItemToTWiki :: PandocMonad m
                => WriterOptions -> Text -> [Block] -> TWiki m Text
listItemToTWiki opts marker (first : rest) = do
  depth <- asks listDepth
  contents <- inlinesToTWiki opts $ blocksToInlines [first]
  nested <- mapM (blockToTWiki opts) rest
  pure $ T.intercalate "\n" $
    (T.replicate depth "   " <> marker <> contents) : nested
listItemToTWiki _ _ [] =
  "" <$ report (UnusualConversion "Cannot render an empty TWiki list item.")

definitionToTWiki :: PandocMonad m
                  => WriterOptions -> ([Inline], [[Block]]) -> TWiki m [Text]
definitionToTWiki opts (term, definitions) = do
  label <- inlinesToTWiki opts term
  mapM (listItemToTWiki opts ("$ " <> label <> ": ")) definitions

htmlBlock :: PandocMonad m => WriterOptions -> Block -> TWiki m Text
htmlBlock opts block = do
  contents <- htmlFragment opts [block]
  pure $ "<literal>\n" <> contents <> "\n</literal>\n"

htmlFragment :: PandocMonad m => WriterOptions -> [Block] -> TWiki m Text
htmlFragment opts blocks = do
  blocks' <- walkM convertNote blocks
  T.replace "%" "&#37;" . T.stripEnd <$>
    writeHtml5String opts{ writerTemplate = Nothing } (Pandoc nullMeta blocks')
 where
  convertNote note@Note{} = do
    chunk <- inlineToChunk opts note
    pure $ RawInline (Format "html") (htmlChunk chunk)
  convertNote inline = pure inline

-- Inline delimiters need whitespace or punctuation at their boundaries.
data Chunk = Chunk
  { htmlChunk :: Text
  , nativeChunk :: Maybe Text
  }

plainChunk :: Text -> Chunk
plainChunk txt = Chunk txt Nothing

inlinesToTWiki :: PandocMonad m => WriterOptions -> [Inline] -> TWiki m Text
inlinesToTWiki opts ils = do
  chunks <- mapM (inlineToChunk opts) (mergeStrings ils)
  forceHtml <- asks useHtmlInlines
  let firstChar chunk next =
        case T.uncons (htmlChunk chunk) of
          Just (c, _) -> Just c
          Nothing -> next
  let suffixes = drop 1 $ scanr firstChar Nothing chunks
  pure $ T.concat $ go forceHtml Nothing (zip chunks suffixes)
 where
  go _ _ [] = []
  go forceHtml previous ((chunk, suffix):rest) =
    let before = maybe True (\c -> isSpace c || c == '(') previous
        after = maybe True (\c -> isSpace c || c `elem` (".,?:)|" :: String)) suffix
        chosen = case nativeChunk chunk of
          Just native | not forceHtml && before && after -> native
          _ -> htmlChunk chunk
        previous' = case T.unsnoc chosen of
          Just (_, c) -> Just c
          Nothing -> previous
    in chosen : go forceHtml previous' rest

mergeStrings :: [Inline] -> [Inline]
mergeStrings (Str txt : rest) =
  let (more, remaining) = span isString rest
      strings = [s | Str s <- more]
  in Str (T.concat (txt : strings)) : mergeStrings remaining
 where
  isString Str{} = True
  isString _ = False
mergeStrings (x : xs) = x : mergeStrings xs
mergeStrings [] = []

formattedChunk :: PandocMonad m
               => WriterOptions -> Text -> Text -> [Inline] -> TWiki m Chunk
formattedChunk opts marker tag ils = do
  contents <- local (\s -> s{ useHtmlInlines = True }) $ inlinesToTWiki opts ils
  let html = "<" <> tag <> ">" <> contents <> "</" <> tag <> ">"
  let native = if T.null contents || T.strip contents /= contents
                  then Nothing else Just (marker <> contents <> marker)
  pure $ Chunk html native

inlineToChunk :: PandocMonad m => WriterOptions -> Inline -> TWiki m Chunk
inlineToChunk _ (Str txt) = pure $ plainChunk $ escapeText txt
inlineToChunk _ Space = pure $ plainChunk " "
inlineToChunk opts SoftBreak = do
  singleLine <- asks noNewlines
  pure $ plainChunk $ if not singleLine && writerWrapText opts == WrapPreserve
                         then "\n" else " "
inlineToChunk _ LineBreak = pure $ plainChunk "%BR%"
inlineToChunk opts (Strong ils) = formattedChunk opts "*" "strong" ils
inlineToChunk opts (Emph ils) = formattedChunk opts "_" "em" ils
inlineToChunk opts (Underline ils) = htmlInline opts "u" ils
inlineToChunk opts (Strikeout ils) = htmlInline opts "del" ils
inlineToChunk opts (Superscript ils) = htmlInline opts "sup" ils
inlineToChunk opts (Subscript ils) = htmlInline opts "sub" ils
inlineToChunk opts (SmallCaps ils) = do
  contents <- local (\s -> s{ useHtmlInlines = True }) $ inlinesToTWiki opts ils
  pure $ plainChunk $ "<span style=\"font-variant:small-caps\">" <>
                      contents <> "</span>"
inlineToChunk opts (Quoted quoteType ils) = do
  contents <- local (\s -> s{ useHtmlInlines = True }) $ inlinesToTWiki opts ils
  let (left, right) = case quoteType of
        SingleQuote -> ("\8216", "\8217")
        DoubleQuote -> ("\8220", "\8221")
  pure $ plainChunk $ left <> contents <> right
inlineToChunk opts (Cite _ ils) =
  plainChunk <$> local (\s -> s{ useHtmlInlines = True }) (inlinesToTWiki opts ils)
inlineToChunk opts (Code attr contents) = do
  attrs <- htmlAttrs opts [] attr
  let escaped = escapeAttribute contents
  let html = "<code" <> attrs <> ">" <> escaped <> "</code>"
  let native = if attr == nullAttr && not (T.null contents) &&
                  T.strip contents == contents && not (T.any (== '\n') contents)
                 then Just $ "=" <> T.replace "=" "&#61;" escaped <> "="
                 else Nothing
  pure $ Chunk html native
inlineToChunk opts (Math mathType contents) =
  plainChunk <$> (texMathToInlines mathType contents >>=
    local (\s -> s{ useHtmlInlines = True }) . inlinesToTWiki opts)
inlineToChunk _ il@(RawInline format contents)
  | format == Format "twiki" || format == Format "html" =
      pure $ plainChunk contents
  | otherwise = plainChunk "" <$ report (InlineNotRendered il)
inlineToChunk opts (Link attr label (target, title)) = do
  let target' = case T.stripPrefix "#" target of
        Just ident -> "#" <> writerIdentifierPrefix opts <> ident
        Nothing -> target
  if T.null title && not (null label) &&
     (attr == nullAttr || attr == ("", ["wikilink"], []))
    then do
      label' <- local (\s -> s{ noNewlines = True }) $ inlinesToTWiki opts label
      pure $ plainChunk $ "[[" <> escapeAttribute (escapeURI target') <>
                          "][" <> label' <> "]]"
    else do
      attrs <- htmlAttrs opts ["href", "title"] attr
      label' <- local (\s -> s{ useHtmlInlines = True, noNewlines = True }) $
        inlinesToTWiki opts label
      let titleAttr = if T.null title then "" else
                        " title=\"" <> escapeAttribute title <> "\""
      pure $ plainChunk $ "<a href=\"" <> escapeAttribute target' <> "\"" <>
                          titleAttr <> attrs <> ">" <> label' <> "</a>"
inlineToChunk opts (Image attr alt (source, title)) = do
  attrs <- htmlAttrs opts ["src", "alt", "title"] attr
  let titleAttr = if T.null title then "" else
                    " title=\"" <> escapeAttribute title <> "\""
  pure $ plainChunk $ "<img src=\"" <> escapeAttribute source <>
                      "\" alt=\"" <> escapeAttribute (stringifyInlines alt) <>
                      "\"" <> titleAttr <> attrs <> " />"
inlineToChunk opts (Note blocks) = do
  n <- gets noteCount
  let num = T.pack $ show $ n + 1
  let prefix = escapeAttribute (writerIdentifierPrefix opts)
  modify $ \s -> s{ notes = blocks : notes s, noteCount = n + 1 }
  pure $ plainChunk $ "<sup><a id=\"" <> prefix <> "pandoc-note-ref-" <> num <>
                      "\" href=\"#" <> prefix <> "pandoc-note-" <> num <> "\">[" <> num <>
                      "]</a></sup>"
inlineToChunk opts il@(Span (ident, classes, kvs) ils)
  | "twiki-macro" : name : extraClasses <- classes
  , validMacroName name
  , all (validMacroName . fst) kvs = do
      let content = stringifyInlines ils
      let args = ["\"" <> escapeAttribute content <> "\"" | not (T.null content)] <>
                 ["class=\"" <> escapeAttribute (T.unwords extraClasses) <> "\"" |
                   not (null extraClasses)] <>
                 [key <> "=\"" <> escapeAttribute value <> "\"" | (key, value) <- kvs]
      let parameters = if null args then "" else "{" <> T.unwords args <> "}"
      pure $ plainChunk $ "%" <> name <> parameters <> "%"
  | "twiki-macro" `elem` classes = do
      report $ InlineNotRendered il
      plainChunk <$> inlinesToTWiki opts ils
  | ident == "" && null classes && null kvs =
      plainChunk <$> local (\s -> s{ useHtmlInlines = True }) (inlinesToTWiki opts ils)
  | otherwise = do
      attrs <- htmlAttrs opts [] (ident, classes, kvs)
      contents <- local (\s -> s{ useHtmlInlines = True }) $ inlinesToTWiki opts ils
      pure $ plainChunk $ "<span" <> attrs <> ">" <> contents <> "</span>"

htmlInline :: PandocMonad m => WriterOptions -> Text -> [Inline] -> TWiki m Chunk
htmlInline opts tag ils = do
  contents <- local (\s -> s{ useHtmlInlines = True }) $ inlinesToTWiki opts ils
  pure $ plainChunk $ "<" <> tag <> ">" <> contents <> "</" <> tag <> ">"

validMacroName :: Text -> Bool
validMacroName name = case T.uncons name of
  Just (c, rest) -> isLetter c && T.all (\x -> isAlphaNum x || x == '_') rest
  Nothing -> False

htmlAttrs :: PandocMonad m => WriterOptions -> [Text] -> Attr -> TWiki m Text
htmlAttrs opts excluded (ident, classes, kvs) = do
  let attrs = [("id", writerIdentifierPrefix opts <> ident) | not (T.null ident)] <>
              [("class", T.unwords classes) | not (null classes)] <>
              [(key, value) | (key, value) <- kvs,
                              T.toLower key `notElem` ("id" : "class" : excluded)]
  forM_ attrs $ \(key, _) ->
    unless (validAttributeName key) $
      report $ UnusualConversion ("Invalid HTML attribute in TWiki output: " <> key)
  pure $ T.concat [" " <> key <> "=\"" <> escapeAttribute value <> "\"" |
                    (key, value) <- attrs, validAttributeName key]

validAttributeName :: Text -> Bool
validAttributeName key = case T.uncons key of
  Just (c, rest) -> (isLetter c || c == '_') &&
                    T.all (\x -> isAlphaNum x || x `elem` ("-_:." :: String)) rest
  Nothing -> False

escapeAttribute :: Text -> Text
escapeAttribute = T.replace "%" "&#37;" . T.replace "\n" "&#10;" .
                  escapeStringForXML

escapeText :: Text -> Text
escapeText = T.concat . go
 where
  go txt
    | T.null txt = []
    | otherwise =
      let (word, rest) = T.span isAlphaNum txt
      in if T.null word
           then case T.uncons txt of
                  Just (c, remaining) -> escapeChar c : go remaining
                  Nothing -> []
           else escapeWord word : go rest
  escapeWord word
    | wikiWord word
    , Just (c, rest) <- T.uncons word =
        "&#" <> T.pack (show (ord c)) <> ";" <> T.concatMap escapeChar rest
    | otherwise = T.concatMap escapeChar word
  wikiWord word =
    let (upper, rest) = T.span isUpper word
        (lower, rest') = T.span (\c -> isLower c || isDigit c) rest
        (upper', _) = T.span isUpper rest'
    in not (T.null upper || T.null lower || T.null upper')
  escapeChar c = case c of
    '&' -> "&amp;"
    '<' -> "&lt;"
    '>' -> "&gt;"
    '*' -> "&#42;"
    '_' -> "&#95;"
    '=' -> "&#61;"
    '%' -> "&#37;"
    '!' -> "&#33;"
    '[' -> "&#91;"
    ']' -> "&#93;"
    '|' -> "&#124;"
    ':' -> "&#58;"
    '@' -> "&#64;"
    '$' -> "&#36;"
    '#' -> "&#35;"
    _   -> T.singleton c

protectBlockStarts :: Text -> Text
protectBlockStarts = T.intercalate "\n" . map protect . T.splitOn "\n"
 where
  protect line
    | "---" `T.isPrefixOf` line = "&#45;" <> T.drop 1 line
    | otherwise = line
