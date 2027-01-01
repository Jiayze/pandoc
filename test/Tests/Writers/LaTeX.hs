{-# LANGUAGE OverloadedStrings #-}
module Tests.Writers.LaTeX (tests) where

import Control.Monad.Identity (runIdentity)
import Data.Text (count, isInfixOf, pack, unpack)
import Test.Tasty
import Test.Tasty.HUnit (HasCallStack, assertBool, assertEqual, testCase)
import Tests.Helpers
import Text.Pandoc
import Text.Pandoc.Arbitrary ()
import Text.Pandoc.Builder

latex :: (ToPandoc a) => a -> String
latex = latexWithOpts def

latexListing :: (ToPandoc a) => a -> String
latexListing = latexWithOpts def{ writerHighlightMethod = IdiomaticHighlighting }

latexWithOpts :: (ToPandoc a) => WriterOptions -> a -> String
latexWithOpts opts = unpack . purely (writeLaTeX opts) . toPandoc

beamerWithOpts :: (ToPandoc a) => WriterOptions -> a -> String
beamerWithOpts opts = unpack . purely (writeBeamer opts) . toPandoc

{-
  "my test" =: X =?> Y

is shorthand for

  test latex "my test" $ X =?> Y

which is in turn shorthand for

  test latex "my test" (X,Y)
-}

infix 4 =:
(=:) :: (ToString a, ToPandoc a, HasCallStack)
     => String -> (a, String) -> TestTree
(=:) = test latex

tests :: [TestTree]
tests = [ testGroup "code blocks"
          [ "in footnotes" =: note (para "hi" <> codeBlock "hi") =?>
            "\\footnote{hi\n\n\\begin{Verbatim}\nhi\n\\end{Verbatim}\n}"
          , test latexListing "identifier" $ codeBlockWith ("id",[],[]) "hi" =?>
            ("\\begin{lstlisting}[label=id]\nhi\n\\end{lstlisting}" :: String)
          , test latexListing "no identifier" $ codeBlock "hi" =?>
            ("\\begin{lstlisting}\nhi\n\\end{lstlisting}" :: String)
          ]
        , testGroup "definition lists"
          [ "with internal link" =: definitionList [(link "#go" "" (str "testing"),
             [plain (text "hi there")])] =?>
            "\\begin{description}\n\\tightlist\n\\item[{\\hyperref[go]{testing}}]\nhi there\n\\end{description}"
          ]
        , testGroup "math"
          [ "escape |" =: para (math "\\sigma|_{\\{x\\}}") =?>
            "\\(\\sigma|_{\\{x\\}}\\)"
          ]
        , testGroup "headers"
          [ test (latexWithOpts def{ writerWrapText = WrapNone
                                    , writerCiteMethod = Natbib })
              "heading citation aliases" $
              headerWith ("heading",[],[]) 1
                (cite [Citation "ref" [Span ("pre",[],[]) [Str "pre"]]
                      [Span ("post",[],[]) [Str "post"]] NormalCitation 0 0]
                      (str "citation")) <> para (str "Body") =?>
            ("\\section[{\\texorpdfstring{\\citep[{pre}][{post}]{ref}}"
            <> "{citation}}]{\\texorpdfstring{"
            <> "\\citep[\\protect\\hypertarget{pre}{}{pre}]"
            <> "[\\protect\\hypertarget{post}{}{post}]{ref}}"
            <> "{citation}}\\label{heading}\\label{pre}\\label{post}\n\nBody\n"
             :: String)
          , test (latexWithOpts def{ writerWrapText = WrapNone })
              "normalized heading aliases are unique" $
              headerWith ("aux20b",[],[]) 1
                (spanWith ("a b",[],[]) (str "A") <> space
                 <> spanWith ("a/b",[],[]) (str "B") <> space
                 <> spanWith ("aux2fb",[],[]) (str "C")) =?>
            ("\\section[ ]{\\texorpdfstring{"
            <> "\\protect\\hypertarget{aux20b}{}{A} "
            <> "\\protect\\hypertarget{aux2fb}{}{B} {C}}{A B C}}"
            <> "\\label{aux20b}\\label{aux2fb}\n" :: String)
          , let template = runIdentity $ compileTemplate []
                             "$include-before$\n$body$"
                opts = def{ writerWrapText = WrapNone
                          , writerTemplate = Just (either error id template) }
                before = headerWith ("ux3b1",[],[]) 6 (str "Deep")
                body = headerWith ("heading",[],[]) 1
                         (text "One " <> spanWith ("α",[],[]) (str "two")
                          <> text " three")
                       <> para (text "See " <> link "#α" "" (str "two")
                                <> str ".")
            in test (latexWithOpts opts) "metadata heading in a book" $
               setMeta "documentclass" (str "book")
                 (setMeta "include-before" before (doc body)) =?>
               ("Deep\n\\chapter[One three]{\\texorpdfstring{One "
                <> "\\protect\\hypertarget{ux3b1}{}{two} three}{One two three}}"
                <> "\\label{heading}\\label{ux3b1}\n\n"
                <> "See \\hyperref[ux3b1]{two}." :: String)
          , let template = runIdentity $ compileTemplate []
                             "$body$$if(show)$\n$unused$$endif$"
                opts = def{ writerWrapText = WrapNone
                          , writerTemplate = Just (either error id template) }
                body = doc $ headerWith ("heading",[],[]) 1
                         (text "One " <> spanWith ("α",[],[]) (str "two")
                          <> text " three")
                       <> para (text "See " <> link "#α" "" (str "two")
                                <> str ".")
                unused = setMeta "unused"
                           (spanWith ("ux3b1",[],[]) (str "unused")) body
                other = setMeta "unused" (headerWith ("hidden",[],[]) 1
                          (spanWith ("ux3b1",[],[]) (str "anchor"))) body
                heading = "\\section[One three]{\\texorpdfstring{One "
                       <> "\\protect\\hypertarget{ux3b1}{}{two} three}"
                       <> "{One two three}}\\label{heading}"
                see = "\n\nSee \\hyperref[ux3b1]{two}."
                expected = heading <> "\\label{ux3b1}" <> see
                check = test (latexWithOpts opts)
            in testGroup "labels after template expansion"
              [ check "unused span" $ unused =?> (expected :: String)
              , check "unused heading" $ other =?> (expected :: String)
              , check "ordinary label after the body" $
                  setMeta "show" True unused =?>
                  (heading <> see <> "\\protect\\phantomsection"
                   <> "\\label{ux3b1}{unused}" :: String)
              ]
          , let renderWith template input =
                  let compiled = runIdentity $ compileTemplate [] template
                      opts = def{ writerWrapText = WrapNone
                                , writerTemplate = Just
                                    (either error id compiled) }
                  in pack $ latexWithOpts opts input
                body = headerWith ("h",["unnumbered","unlisted"],[]) 1
                         (spanWith ("\x03b1",[],[]) (str "x"))
                       <> para (link "#ux3b1" "" (str "Existing"))
                ordinary = para (spanWith ("ux3b1",[],[]) (str "Existing"))
                withOrdinary = setMeta "include-before" ordinary (doc body)
                headingTarget = "\\protect\\hypertarget{ux3b1}{}{x}"
                ordinaryLabel = "\\protect\\phantomsection"
                             <> "\\label{ux3b1}{Existing}"
                check template = do
                  let output = renderWith template withOrdinary
                  assertEqual "one normalized label" 1
                    (count "\\label{ux3b1}" output)
                  assertBool "ordinary label retained"
                    (ordinaryLabel `isInfixOf` output)
                  assertBool "heading named target retained"
                    (headingTarget `isInfixOf` output)
                  assertBool "link retained"
                    ("\\hyperref[ux3b1]{Existing}" `isInfixOf` output)
            in testGroup "labels in aligned template blocks"
              [ testCase "aligned ordinary label" $
                  check "$include-before/left 100$\n$body$"
              , testCase "aligned heading alias" $
                  check "$include-before$\n$body/left 100$"
              , testCase "aligned heading without ordinary label" $ do
                  let output = renderWith "$body/left 100$" (doc body)
                  assertEqual "one heading alias" 1
                    (count "\\label{ux3b1}" output)
                  assertBool "alias points to heading"
                    ("\\label{h}\\label{ux3b1}" `isInfixOf` output)
                  assertBool "heading named target retained"
                    (headingTarget `isInfixOf` output)
                  assertBool "link retained"
                    ("\\hyperref[ux3b1]{Existing}" `isInfixOf` output)
              ]
          , "unnumbered header" =:
            headerWith ("foo",["unnumbered"],[]) 1
              (text "Header 1" <> note (plain $ text "note")) =?>
            "\\section*{\\texorpdfstring{Header 1\\footnote{note}}{Header 1}}\\label{foo}\n\\addcontentsline{toc}{section}{Header 1}\n"
          , "in list item" =:
            bulletList [header 2 (text "foo")] =?>
            "\\begin{itemize}\n\\item ~\n  \\subsection{foo}\n\\end{itemize}"
          , "in definition list item" =:
            definitionList [(text "foo", [header 2 (text "bar"),
                                          para $ text "baz"])] =?>
            "\\begin{description}\n\\item[foo] ~ \n\\subsection{bar}\n\nbaz\n\\end{description}"
          , "containing image" =:
            header 1 (image "imgs/foo.jpg" "" (text "Alt text")) =?>
            "\\section{\\texorpdfstring{\\protect\\pandocbounded{\\includegraphics[keepaspectratio,alt={Alt\ntext}]{imgs/foo.jpg}}}{[Alt text]}}"
          ]
        , testGroup "inline code"
          [ "struck out and highlighted" =:
            strikeout (codeWith ("",["haskell"],[]) "foo" <> space
              <> str "bar") =?>
            "\\st{\\mbox{\\VERB|\\NormalTok{foo}|} bar}"
          , "struck out and not highlighted" =:
            strikeout (code "foo" <> space
              <> str "bar") =?>
            "\\st{\\mbox{\\texttt{foo}} bar}"
          , "single quotes" =:
              code "dog's" =?> "\\texttt{dog\\textquotesingle{}s}"
          , "backtick" =:
              code "`nu?`" =?> "\\texttt{\\textasciigrave{}nu?\\textasciigrave{}}"
          ]
        , testGroup "inline note"
          [ "Big note in emph" =:
              emph (str "This sentence"
                    <> note (para (str "paragraph1")
                             <> para (str "paragraph2"))
                    <> str " has footnote.")
              =?>
                 "\\emph{This sentence}\\footnote{paragraph1\n\n  paragraph2}"
                 <> "\\emph{ has footnote.}"
           , "Big note in strong" =:
              strong (str "This sentence"
                      <> note (para (str "paragraph1")
                               <> para (str "paragraph2"))
                      <> str " has footnote.")
              =?>
                 "\\textbf{This sentence}\\footnote{paragraph1\n\n  paragraph2}"
                 <> "\\textbf{ has footnote.}"

           , "Big note in underline" =:
              underline (str "This sentence"
                         <> note (para (str "paragraph1")
                                  <> para (str "paragraph2"))
                         <> str " has footnote.")
              =?>
                 "\\ul{This sentence}\\footnote{paragraph1\n\n  paragraph2}"
                 <> "\\ul{ has footnote.}"

           , "Big note in strikeout" =:
              strikeout (str "This sentence"
                         <> note (para (str "paragraph1")
                                  <> para (str "paragraph2"))
                         <> str " has footnote.")
              =?>
                 "\\st{This sentence}\\footnote{paragraph1\n\n  paragraph2}"
                 <> "\\st{ has footnote.}"

           , "Small note in emph" =:
              emph (str "This sentence"
                    <> note (para (str "paragraph"))
                    <> str " has footnote.")
              =?>
                 "\\emph{This sentence\\footnote{paragraph} has footnote.}"

           , "Big note nested in emph and strong" =:
              emph (str "This "
                    <> strong (str "nested sentence "
                               <> note (para (str "paragraph1")
                                        <> para (str "paragraph2"))
                               <> str "has ")
                    <> str "footnote."
              )
              =?>
                 "\\emph{This \\textbf{nested sentence }}\\footnote{paragraph1\n\n"
                 <> "  paragraph2}\\emph{\\textbf{has }footnote.}"

          , "Two Big notes in emph" =:
              emph (str "This sentence"
                    <> note (para (str "1-paragraph1")
                             <> para (str "1-paragraph2"))
                    <> str " has"
                    <> note (para (str "2-paragraph1")
                             <> para (str "2-paragraph2"))
                    <> str " footnote.")
              =?>
                 "\\emph{This sentence}\\footnote{1-paragraph1\n\n  1-paragraph2}"
                 <> "\\emph{ has}\\footnote{2-paragraph1\n\n  2-paragraph2}"
                 <> "\\emph{ footnote.}"
          ]
        , testGroup "writer options"
          [ testGroup "top-level division" $
            let
              headers =  header 1 (text "header1")
                      <> header 2 (text "header2")
                      <> header 3 (text "header3")

              latexTopLevelDiv :: (ToPandoc a) => TopLevelDivision -> a -> String
              latexTopLevelDiv division =
                latexWithOpts def{ writerTopLevelDivision = division }

              beamerTopLevelDiv :: (ToPandoc a)
                                => TopLevelDivision -> a -> String
              beamerTopLevelDiv division =
                beamerWithOpts def { writerTopLevelDivision = division }
            in
            [ test (latexTopLevelDiv TopLevelSection)
                   "sections as top-level" $ headers =?>
              unlines [ "\\section{header1}\n"
                      , "\\subsection{header2}\n"
                      , "\\subsubsection{header3}"
                      ]
            , test (latexTopLevelDiv TopLevelChapter)
                   "chapters as top-level" $ headers =?>
              unlines [ "\\chapter{header1}\n"
                      , "\\section{header2}\n"
                      , "\\subsection{header3}"
                      ]
            , test (latexTopLevelDiv TopLevelPart)
                   "parts as top-level" $ headers =?>
              unlines [ "\\part{header1}\n"
                      , "\\chapter{header2}\n"
                      , "\\section{header3}"
                      ]
            , test (latexTopLevelDiv TopLevelDefault)
                   "default top-level" $ headers =?>
              unlines [ "\\section{header1}\n"
                      , "\\subsection{header2}\n"
                      , "\\subsubsection{header3}"
                      ]
            , test (beamerTopLevelDiv TopLevelSection)
                   "sections as top-level in beamer" $ headers =?>
              unlines [ "\\section{header1}\n"
                      , "\\subsection{header2}\n"
                      , "\\subsubsection{header3}"
                      ]
            , test (beamerTopLevelDiv TopLevelChapter)
                   "chapters are as part in beamer" $ headers =?>
              unlines [ "\\part{header1}\n"
                      , "\\section{header2}\n"
                      , "\\subsection{header3}"
                      ]
            , test (beamerTopLevelDiv TopLevelPart)
                   "parts as top-level in beamer" $ headers =?>
              unlines [ "\\part{header1}\n"
                      , "\\section{header2}\n"
                      , "\\subsection{header3}"
                      ]
            , test (beamerTopLevelDiv TopLevelDefault)
                   "default top-level in beamer" $ headers =?>
              unlines [ "\\section{header1}\n"
                      , "\\subsection{header2}\n"
                      , "\\subsubsection{header3}"
                      ]
            , test (latexTopLevelDiv TopLevelPart)
                   "part top-level, section not in toc" $
                   (   headerWith ("", ["unnumbered"], []) 1 (text "header1")
                    <> headerWith ("", ["unnumbered"], []) 2 (text "header2")
                    <> headerWith ("", ["unnumbered"], []) 3 (text "header3")
                    <> headerWith ("", ["unnumbered"], []) 4 (text "header4")
                    <> headerWith ("", ["unnumbered"], []) 5 (text "header5")
                    <> headerWith ("", ["unnumbered"], []) 6 (text "header6"))
                   =?>
              unlines [ "\\part*{header1}"
                      , "\\addcontentsline{toc}{part}{header1}\n"
                      , "\\chapter*{header2}"
                      , "\\addcontentsline{toc}{chapter}{header2}\n"
                      , "\\section*{header3}"
                      , "\\addcontentsline{toc}{section}{header3}\n"
                      , "\\subsection*{header4}"
                      , "\\addcontentsline{toc}{subsection}{header4}\n"
                      , "\\subsubsection*{header5}"
                      , "\\addcontentsline{toc}{subsubsection}{header5}\n"
                      , "\\paragraph*{header6}"
                      , "\\addcontentsline{toc}{paragraph}{header6}"
                      ]
            ]
          ]
        , testGroup "figures"
          [ "placement" =:
            figureWith ("", [], [("latex-placement", "htbp")])
            (simpleCaption $ plain "caption")
            (plain $ image (pack "img.jpg") (pack "") (text "alt text"))
            =?>
              "\\begin{figure}[htbp]\n\\centering\n"
              <> "\\pandocbounded{\\includegraphics[keepaspectratio,alt={alt\ntext}]{img.jpg}}\n"
              <> "\\caption{caption}\n\\end{figure}"
          ]
        ]
