module Part7.Tests where

import Data.Either (isLeft)
import Part7.Lang
import Test.Tasty.HUnit

unit_emptyDocument :: Assertion
unit_emptyDocument = parse " \r\n// comment only" @?= Right (Lang [])

unit_entries :: Assertion
unit_entries =
  parse "item apple price = -1.25 +2 ripe=#true #false #null" @?=
    Right (Lang [Node "item"
      [ Argument (Str "apple"), Property "price" (FloatVal (-1.25))
      , Argument (IntVal 2), Property "ripe" (Boolean True)
      , Argument (Boolean False), Argument Null
      ] []])

unit_children :: Assertion
unit_children =
  parse "app {\r\n  server { port 80; log #true } // settings\r\n  empty {}\n}; end;" @?=
    Right (Lang
      [ Node "app" []
          [ Node "server" []
              [ Node "port" [Argument (IntVal 80)] []
              , Node "log" [Argument (Boolean True)] []
              ]
          , Node "empty" [] []
          ]
      , Node "end" [] []
      ])

unit_quotedStrings :: Assertion
unit_quotedStrings =
  parse "\"a node\" \"a key\"=\"a\\n\\\"b\\\"\\\\//;{}\" // end" @?=
    Right (Lang [Node "a node" [Property "a key" (Str "a\n\"b\"\\//;{}")] []])

unit_invalidDocuments :: Assertion
unit_invalidDocuments = mapM_ check
  [ "node key=", "node { child", "node }", "node \"unfinished", "node \"\\q\""
  , "node 12abc", "node #truex", "node 1.", "node {} another", "node\n=bad"
  ]
  where
    check input = assertBool ("Expected failure for " ++ show input) (isLeft (parse input))
