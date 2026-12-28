{- AUTOCOLLECT.TEST -}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
module Test.Language.BMake.AST.Parse
  ( {- AUTOCOLLECT.TEST.export -}
  ) where

import Data.FileEmbed (embedStringFile, makeRelativeToProject)
import Data.List.NonEmpty qualified as NE
import Data.Text.Lazy qualified as TL
import Language.BMake.AST (parseMakefile, exactPrintMakefile)
import Language.BMake.AST.ExactPrint (ExactPrint, EndOfLine(..))
import Language.BMake.AST.Types
import Prelude hiding (EQ)
import Test.Tasty.HUnit ((@?=), testCase)

-- example-00
ex00 :: TL.Text
ex00 = $(makeRelativeToProject "tests/data/example-00.mk" >>= embedStringFile)

ex00' :: Makefile ExactPrint
ex00' = Makefile
        [ BBlank $ Blank ("", EOL) (Just " $NetBSD$")
        , BBlank $ Blank ("", EOL) Nothing
        , BAssignment $ Assignment ("", "\t", EOL) (Value "" "FOO") Set [Value "" "foo"] Nothing
        , BAssignment $ Assignment ("", "\t", EOL) (Value "" "BAR") Append [Value " " "bar", Value "" "baz"] Nothing
        , BBlank $ Blank ("", EOL) Nothing
        , BDirective . DInclude $ Include ("", "", " ", "", EOL) Normal User "../../foo.mk" Nothing
        ]

test =
  testCase "parse example-00.mk" $
  parseMakefile ex00 @?= Right ex00'

test =
  testCase "roundtrip example-00.mk" $
  exactPrintMakefile ex00' @?= ex00

-- example-01
ex01 :: TL.Text
ex01 = $(makeRelativeToProject "tests/data/example-01.mk" >>= embedStringFile)

ex01' :: Makefile ExactPrint
ex01' = Makefile
        [ BDirective . DConditional $
          Conditional () ( NE.fromList
                           [ CondBranch
                             (Ifdef ("", "", " ") True (Expr ("", "") (Value "" "FOO")) Nothing)
                             (Makefile [ BDirective . DInclude $
                                         Include ("", "  ", " ", "", EOL) Normal User "foo.mk" Nothing
                                       ])
                           ]
                         ) Nothing (EndIf ("", "", "", EOL) Nothing)
        ]

test =
  testCase "parse example-01.mk" $
  parseMakefile ex01 @?= Right ex01'

test =
  testCase "roundtrip example-01.mk" $
  exactPrintMakefile ex01' @?= ex01

-- example-02
ex02 :: TL.Text
ex02 = $(makeRelativeToProject "tests/data/example-02.mk" >>= embedStringFile)

ex02' :: Makefile ExactPrint
ex02' = Makefile
        [ BDirective . DFor $
          ForLoop
          ( For
            ("", "", " ", " ")
            (NE.fromList [Value " " "i"])
            "foo bar baz "
            (Just " comment")
          )
          ( Makefile
            [ BAssignment $ Assignment ("", " ", EOL) (Value "" "VAR") Append [Value "" "${i}"] Nothing
            ]
          )
          ( EndFor ("", "", "", EOL) Nothing )
        ]

test =
  testCase "parse example-02.mk" $
  parseMakefile ex02 @?= Right ex02'

test =
  testCase "roundtrip example-02.mk" $
  exactPrintMakefile ex02' @?= ex02

-- example-03
ex03 :: TL.Text
ex03 = $(makeRelativeToProject "tests/data/example-03.mk" >>= embedStringFile)

ex03' :: Makefile ExactPrint
ex03' = Makefile
        [ BDirective . DConditional $
          Conditional () ( NE.fromList
                           [ CondBranch
                             (If ("", "", " ") (Not "" (Expr ("", "") (EDefined "FOO"))) Nothing)
                             (Makefile [BAssignment $ Assignment ("", "", EOL) (Value "" "FOO") ExpandThenSet [] Nothing])
                           ]
                         ) Nothing (EndIf ("", "", "", EOL) Nothing)
        ]

test =
  testCase "parse example-03.mk" $
  parseMakefile ex03 @?= Right ex03'

test =
  testCase "roundtrip example-03.mk" $
  exactPrintMakefile ex03' @?= ex03

-- example-04
ex04 :: TL.Text
ex04 = $(makeRelativeToProject "tests/data/example-04.mk" >>= embedStringFile)

ex04' :: Makefile ExactPrint
ex04' = Makefile
        [ BDirective . DConditional $
          Conditional () ( NE.fromList
                           [ CondBranch
                             (If ("", "", " ") (And () ( NE.fromList
                                                         [ Expr ("", " ") (EDefined "FOO")
                                                         , Not " " (Expr ("", "") (EDefined "BAR"))
                                                         ]
                                                       )) Nothing)
                             (Makefile [BAssignment $ Assignment ("", "", EOL) (Value "" "FOO") Set [] Nothing])
                           ]
                         ) Nothing (EndIf ("", "", "", EOL) Nothing)
        ]

test =
    testCase "parse example-04.mk" $
    parseMakefile ex04 @?= Right ex04'

test =
    testCase "roundtrip example-04.mk" $
    exactPrintMakefile ex04' @?= ex04

-- example-05
ex05 :: TL.Text
ex05 = $(makeRelativeToProject "tests/data/example-05.mk" >>= embedStringFile)

ex05' :: Makefile ExactPrint
ex05' = Makefile
        [ BDirective . DConditional $
          Conditional () ( NE.fromList
                           [ CondBranch
                             (If ("", "", " ") (ExpLE ( "", "", ""
                                                      , Expr ("", "") (ECompare " " (Value " " "${FOO}")
                                                                                    (Just (EQ, Value "" "\"0\"")))
                                                      )
                                               ) Nothing)
                             (Makefile [BAssignment $ Assignment ("", "", EOL) (Value "" "FOO") Set [] Nothing])
                           ]
                         ) Nothing (EndIf ("", "", "", EOL) Nothing)
        ]

test =
    testCase "parse example-05.mk" $
    parseMakefile ex05 @?= Right ex05'

test =
    testCase "roundtrip example-05.mk" $
    exactPrintMakefile ex05' @?= ex05

-- example-06
ex06 :: TL.Text
ex06 = $(makeRelativeToProject "tests/data/example-06.mk" >>= embedStringFile)

ex06' :: Makefile ExactPrint
ex06' = Makefile
        [ BDirective . DConditional $
          Conditional () ( NE.fromList
                           [ CondBranch
                             (If ("", "", " ") (ExpLE ( "", "", ""
                                                      , Expr ("", "") (ECompare " " (Value " " "${FOO}")
                                                                                    (Just (EQ, Value "" "0")))
                                                      )
                                               ) Nothing)
                             (Makefile [BAssignment $ Assignment ("", "", EOL) (Value "" "FOO") Set [] Nothing])
                           ]
                         ) Nothing (EndIf ("", "", "", EOL) Nothing)
        ]

test =
    testCase "parse example-06.mk" $
    parseMakefile ex06 @?= Right ex06'

test =
    testCase "roundtrip example-06.mk" $
    exactPrintMakefile ex06' @?= ex06

-- example-07
ex07 :: TL.Text
ex07 = $(makeRelativeToProject "tests/data/example-07.mk" >>= embedStringFile)

ex07' :: Makefile ExactPrint
ex07' = Makefile
        [ BDirective . DConditional $
          Conditional () ( NE.fromList
                           [ CondBranch
                             (If ("", "", " ") (Expr ("", "") (ECompare "" (Value "" "${FOO}") Nothing)) Nothing)
                             (Makefile [BAssignment $ Assignment ("", "", EOL) (Value "" "FOO") Set [] Nothing])
                           ]
                         ) Nothing (EndIf ("", "", "", EOL) Nothing)
        ]

test =
    testCase "parse example-07.mk" $
    parseMakefile ex07 @?= Right ex07'

test =
    testCase "roundtrip example-07.mk" $
    exactPrintMakefile ex07' @?= ex07
