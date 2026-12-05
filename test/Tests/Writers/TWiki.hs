{-# LANGUAGE OverloadedStrings #-}
module Tests.Writers.TWiki (tests) where

import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit (HasCallStack, assertBool, testCase, (@?=))
import Tests.Helpers
import Text.Pandoc
import Text.Pandoc.Builder
import Text.Pandoc.Format (formatFromFilePaths, formatName)

twiki :: ToPandoc a => a -> Text
twiki = purely (writeTWiki def) . toPandoc

roundtrip :: Pandoc -> Pandoc
roundtrip = purely $ \document -> writeTWiki def document >>= readTWiki def

infix 4 =:
(=:) :: (ToString a, ToPandoc a, HasCallStack)
     => String -> (a, Text) -> TestTree
(=:) = test twiki

tests :: [TestTree]
tests =
  [ testGroup "formatting"
    [ "bold" =: strong "bold" =?> "*bold*"
    , "italic" =: emph "italic" =?> "_italic_"
    , "code" =: code "a=b" =?> "=a&#61;b="
    , "adjacent formatted and plain text"
        =: (strong "bold" <> str "suffix")
        =?> "<strong>bold</strong>suffix"
    , "adjacent formatted elements"
        =: (emph "one" <> strong "two")
        =?> "<em>one</em><strong>two</strong>"
    , "nested formatting"
        =: strong (emph "inside" <> space <> str "outside")
        =?> "*<em>inside</em> outside*"
    , "quoted formatting uses safe delimiters"
        =: singleQuoted (strong "word")
        =?> "\8216<strong>word</strong>\8217"
    ]
  , testGroup "escaping"
    [ "literal wiki syntax"
        =: str "*bold* _em_ =code= %TEST%"
        =?> "&#42;bold&#42; &#95;em&#95; &#61;code&#61; &#37;TEST&#37;"
    , "literal WikiWord" =: str "WikiWord" =?> "&#87;ikiWord"
    , "adjacent strings cannot form a WikiWord"
        =: (str "Wiki" <> str "Word") =?> "&#87;ikiWord"
    , "literal link and table delimiters"
        =: str "[[x]]|y" =?> "&#91;&#91;x&#93;&#93;&#124;y"
    , "literal URL is not autolinked"
        =: str "https://example.com" =?> "https&#58;//example.com"
    , "horizontal rule in a paragraph"
        =: para (str "---") =?> "&#45;--\n"
    ]
  , testGroup "blocks"
    [ "header and anchor"
        =: headerWith ("my-heading", [], []) 2 "Heading"
        =?> "---++ <a id=\"my-heading\"></a>Heading\n"
    , "unnumbered header"
        =: headerWith ("", ["unnumbered"], []) 1 "Heading"
        =?> "---+!! Heading\n"
    , "verbatim code"
        =: codeBlock "line one\nline two"
        =?> "<verbatim>\nline one\nline two\n</verbatim>\n"
    , "code containing macros and closing tags"
        =: codeBlock "%TEST%\n</verbatim>"
        =?> "<pre>&#37;TEST&#37;&#10;&lt;/verbatim&gt;</pre>\n"
    , "block quote"
        =: blockQuote (para "quoted")
        =?> "<blockquote>\nquoted\n</blockquote>\n"
    , "raw TWiki"
        =: rawBlock "twiki" "%TOC%"
        =?> "%TOC%"
    ]
  , testGroup "links and macros"
    [ "link with escaped query"
        =: link "https://example.com/?a=1&b=2" "" "label"
        =?> "[[https://example.com/?a=1&amp;b=2][label]]"
    , "image attributes"
        =: imageWith ("", [], [("width", "20")]) "img.png" "title" "alt"
        =?> "<img src=\"img.png\" alt=\"alt\" title=\"title\" width=\"20\" />"
    , "macro without arguments"
        =: spanWith ("", ["twiki-macro", "TEST"], []) mempty
        =?> "%TEST%"
    , "macro with arguments"
        =: spanWith ("", ["twiki-macro", "TEST", "extra"], [("key", "a\"b")])
                    (str "default value")
        =?> "%TEST{\"default value\" class=\"extra\" key=\"a&quot;b\"}%"
    ]
  , testGroup "lists and tables"
    [ "nested lists"
        =: bulletList [para "first" <> orderedList [para "nested"], para "last"]
        =?> "   * first\n      1. nested\n   * last\n"
    , "ordered list style"
        =: orderedListWith (1, UpperRoman, DefaultDelim) [para "first", para "last"]
        =?> "   I. first\n   I. last\n"
    , "definition list"
        =: definitionList [(str "term", [para "definition"])]
        =?> "   $ term: definition\n"
    , testCase "multiple definitions preserve a single term" $ do
        let output = twiki $
              definitionList [(str "term", [para "first", para "second"])]
        assertBool "complex definition list uses HTML" $
          "<dl>" `T.isInfixOf` output && length (T.breakOnAll "term" output) == 1
    , "table with a literal pipe"
        =: simpleTable [plain "A", plain "B"]
             [[plain (str "x|y"), plain (strong "bold")]]
        =?> "| *A* | *B* |\n| x&#124;y | <strong>bold</strong> |\n"
    , "table with a pipe in an image attribute"
        =: simpleTable [] [[plain $ image "img|name.png" "" "alt"]]
        =?> "| <img src=\"img&#124;name.png\" alt=\"alt\" /> |\n"
    , testCase "complex lists preserve blocks as HTML" $ do
        let output = twiki $ bulletList [para "first" <> para "second"]
        assertBool "complex list uses literal HTML" ("<literal>" `T.isInfixOf` output)
        assertBool "both paragraphs are preserved" $
          "first" `T.isInfixOf` output && "second" `T.isInfixOf` output
    , testCase "non-default ordered-list start is preserved" $ do
        let output = twiki $ orderedListWith (3, Decimal, Period) [para "item"]
        assertBool "HTML list retains start" ("start=\"3\"" `T.isInfixOf` output)
    , testCase "complex table cells preserve paragraphs" $ do
        let output = twiki $ simpleTable [] [[para "first" <> para "second"]]
        assertBool "complex table uses literal HTML" $
          "<literal>" `T.isInfixOf` output && "<table" `T.isInfixOf` output
        assertBool "both paragraphs are preserved" $
          "first" `T.isInfixOf` output && "second" `T.isInfixOf` output
    , testCase "table attributes are preserved" $ do
        let table' = case toPandoc $ simpleTable [] [[plain "cell"]] of
              Pandoc meta [Table _ tableCaption specs tableHead bodies tableFoot] ->
                Pandoc meta [Table ("tab", ["styled"], []) tableCaption
                                   specs tableHead bodies tableFoot]
              _ -> error "expected a table"
        let output = twiki table'
        assertBool "attributed table uses HTML" $
          "<literal>" `T.isInfixOf` output &&
          "id=\"tab\"" `T.isInfixOf` output &&
          "class=\"styled\"" `T.isInfixOf` output
    , testCase "bold first row does not become a header" $ do
        let document = toPandoc $ simpleTable [] [[plain $ strong "bold"]]
        twiki document @?= "| <strong>bold</strong> |\n"
        case roundtrip document of
          Pandoc _ [Table _ _ _
                    (TableHead _ [Row _ [Cell _ _ _ _ []]])
                    [TableBody _ _ _
                      [Row _ [Cell _ _ _ _ [Plain [Strong [Str "bold"]]]]]]
                    _] -> pure ()
          result -> assertBool ("unexpected table: " <> show result) False
    ]
  , testGroup "reader round trips"
    [ testCase "literal text and automatic links" $ do
        let document = toPandoc $ para (text "!WikiWord %TEST% https://example.com")
        roundtrip document @?= document
    , testCase "literal markup and block delimiters" $
        mapM_ (\value -> let document = toPandoc $ para (text value)
                         in roundtrip document @?= document)
          [ "*bold*", "_em_", "=code=", "%TEST%", "[[Topic]]"
          , "|a|b|", "!WikiWord", "a:b@example.com", "---+ heading", "<nop>"
          ]
    , testCase "adjacent inline formatting" $ do
        let document = toPandoc $ para $
              strong "bold" <> str "suffix" <> space <> emph "one" <> strong "two"
        roundtrip document @?= document
    , testCase "inline code with delimiters" $ do
        let document = toPandoc $ para (code "a=%TEST%")
        roundtrip document @?= document
    , testCase "header identifier" $ do
        let document = toPandoc $ headerWith ("my-heading", [], []) 2 "Heading"
        roundtrip document @?= document
    , testCase "macro parameters and adjacency" $ do
        let macro = spanWith ("", ["twiki-macro", "TEST", "extra"],
                              [("key", "a\"b")]) (str "default value")
        let document = toPandoc $ para (macro <> str "next")
        roundtrip document @?= document
    , testCase "empty and leading-space macro parameters" $ do
        let attrs = ("", ["twiki-macro", "TEST"],
                     [("empty", ""), ("padded", "  value")])
        let macro = spanWith attrs mempty
        let document = toPandoc $ para macro
        case roundtrip document of
          Pandoc _ [Para [Span parsedAttrs content]] -> do
            parsedAttrs @?= attrs
            assertBool "macro content is empty" (all (== Str "") content)
          result -> assertBool ("unexpected macro: " <> show result) False
    , testCase "parameterless macro followed by text" $ do
        let macro = spanWith ("", ["twiki-macro", "TEST"], []) mempty
        let document = toPandoc $ para (macro <> str "next")
        roundtrip document @?= document
    , testCase "link target with entities" $ do
        let document = toPandoc $ para $
              link "https://example.com/?a=1&b=2" "" "label"
        roundtrip document @?= document
    , testCase "unescaped query parameters are not entities" $ do
        let input = "[[https://example.com/?a=1&copy][label]]"
        let document = toPandoc $ para $
              link "https://example.com/?a=1&copy" "" "label"
        purely (readTWiki def) (input :: Text) @?= document
    , testCase "preformatted code entities" $ do
        let document = toPandoc $ codeBlock "%TEST%\n</verbatim>"
        roundtrip document @?= document
    , testCase "code block leading and trailing blank lines" $ do
        let document = toPandoc $ codeBlock "\nline\n\n"
        roundtrip document @?= document
    , testCase "table with only a header" $ do
        let document = toPandoc $ simpleTable [plain "Header"] []
        case roundtrip document of
          Pandoc _ [Table _ _ _ (TableHead _ [_]) _ _] -> pure ()
          result -> assertBool ("unexpected table: " <> show result) False
    ]
  , testGroup "integration"
    [ testCase "TWiki file extensions" $ do
        (formatName <$> formatFromFilePaths ["page.twiki"]) @?= Just "twiki"
        (formatName <$> formatFromFilePaths ["page.tml"]) @?= Just "twiki"
    , testCase "footnotes have distinct references and bodies" $ do
        let output = twiki $ para $
              str "text" <> note (para "first note") <> note (para "second note")
        assertBool "references are distinct" $
          "pandoc-note-ref-1" `T.isInfixOf` output &&
          "pandoc-note-ref-2" `T.isInfixOf` output
        assertBool "note bodies are present" $
          "first note" `T.isInfixOf` output && "second note" `T.isInfixOf` output
    , testCase "footnotes inside HTML fallback blocks share the note sequence" $ do
        let item body = bulletList [para (str "item" <> note (para body)) <>
                                    para "second paragraph"]
        let output = twiki $ item "first note" <> item "second note"
        assertBool "references and targets are distinct" $
          "id=\"pandoc-note-ref-1\"" `T.isInfixOf` output &&
          "id=\"pandoc-note-ref-2\"" `T.isInfixOf` output &&
          "id=\"pandoc-note-1\"" `T.isInfixOf` output &&
          "id=\"pandoc-note-2\"" `T.isInfixOf` output
        assertBool "note bodies are present" $
          "first note" `T.isInfixOf` output && "second note" `T.isInfixOf` output
    , testCase "nested footnotes are not lost" $ do
        let output = twiki $ para $ note $
              para (str "outer" <> note (para "inner"))
        assertBool "both notes have references and bodies" $
          "id=\"pandoc-note-ref-1\"" `T.isInfixOf` output &&
          "id=\"pandoc-note-ref-2\"" `T.isInfixOf` output &&
          "outer" `T.isInfixOf` output && "inner" `T.isInfixOf` output
    , testCase "fragment output ignores notes in unused metadata" $ do
        let metadata = setMeta "title" (MetaInlines [Note [Para [Str "metadata note"]]])
                              nullMeta
        let document = Pandoc metadata [Para [Str "body"]]
        twiki document @?= "body\n"
    , testCase "identifier prefix is applied to anchors and links" $ do
        let document = toPandoc $
              headerWith ("section", [], []) 1 "Section" <>
              para (link "#section" "" "jump")
        let output = purely (writeTWiki def{ writerIdentifierPrefix = "p-" }) document
        assertBool "prefixed anchor and target" $
          "id=\"p-section\"" `T.isInfixOf` output &&
          "[[#p-section][jump]]" `T.isInfixOf` output
    , testCase "preserved line breaks cannot introduce a heading" $ do
        let document = toPandoc $ para (str "first" <> softbreak <> str "---+not a heading")
        let output = purely (writeTWiki def{ writerWrapText = WrapPreserve }) document
        output @?= "first\n&#45;--+not a heading\n"
    ]
  ]
