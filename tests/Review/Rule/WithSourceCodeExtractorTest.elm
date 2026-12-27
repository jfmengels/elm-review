module Review.Rule.WithSourceCodeExtractorTest exposing (all)

import Elm.Syntax.Node as Node
import Elm.Syntax.Range exposing (Range)
import Expect exposing (Expectation)
import Review.Rule as Rule exposing (Rule)
import Review.Test
import Test exposing (Test, describe, test)


all : Test
all =
    describe "Review.Rule.withSourceCodeExtractor"
        [ test "should extract a part of a line" <|
            \() ->
                { start = { row = 2, column = 5 }, end = { row = 2, column = 8 } }
                    |> expectToExtract "123"
        , test "should extract a range that ends on the next line" <|
            \() ->
                { start = { row = 2, column = 5 }, end = { row = 3, column = 2 } }
                    |> expectToExtract "123\nb"
        , test "should extract a range that covers multiple lines" <|
            \() ->
                { start = { row = 4, column = 5 }, end = { row = 6, column = 7 } }
                    |> expectToExtract """let
        c = "é🌈à"
    in"""
        , test "should count Unicode characters as a single character" <|
            \() ->
                { start = { row = 5, column = 15 }, end = { row = 5, column = 17 } }
                    |> expectToExtract "🌈à"
        , test "should stop at the end of the file" <|
            \() ->
                { start = { row = 7, column = 5 }, end = { row = 20, column = 1 } }
                    |> expectToExtract "c\n"
        , test "should not extract anything after the end of the file" <|
            \() ->
                { start = { row = 20, column = 1 }, end = { row = 21, column = 1 } }
                    |> expectToExtract ""
        ]


expectToExtract : String -> Range -> Expectation
expectToExtract expected range =
    """module A exposing (..)
a = 123
b =
    let
        c = "é🌈à"
    in
    c
"""
        |> Review.Test.run (rule range)
        |> Review.Test.expectErrors
            [ Review.Test.error
                { message = "Extracted: " ++ expected
                , details = [ "No details" ]
                , under = "module A exposing (..)"
                }
            ]


rule : Range -> Rule
rule range =
    Rule.newModuleRuleSchemaUsingContextCreator "TestRule"
        (Rule.initContextCreator (\extractSourceCode () -> extractSourceCode range)
            |> Rule.withSourceCodeExtractor
        )
        |> Rule.withModuleDefinitionVisitor
            (\node extracted ->
                ( [ Rule.error
                        { message = "Extracted: " ++ extracted
                        , details = [ "No details" ]
                        }
                        (Node.range node)
                  ]
                , extracted
                )
            )
        |> Rule.fromModuleRuleSchema
