module Review.LazilyParsedModuleTest exposing (all)

import Elm.Parser
import Elm.Syntax.Exposing as Exposing
import Elm.Syntax.Expression as Expression exposing (Expression)
import Elm.Syntax.File exposing (File)
import Elm.Syntax.Module as Module
import Elm.Syntax.Node as Node exposing (Node(..))
import Elm.Syntax.Range as Range
import Expect
import Review.ModuleNameLookupTable as ModuleNameLookupTable exposing (ModuleNameLookupTable)
import Review.Options as ReviewOptions
import Review.Project as Project exposing (Project)
import Review.Rule as Rule exposing (Error, Rule)
import Test exposing (Test, describe, test)


all : Test
all =
    describe "Review.Project.addLazilyParsedModule"
        [ test "should report the same errors as when the AST is kept in memory" <|
            \() ->
                let
                    errors : List ( String, String )
                    errors =
                        review (project addLazily)
                in
                Expect.all
                    [ \() -> Expect.equal (review (project addEagerly)) errors
                    , \() -> Expect.equal [ ( "src/Main.elm", "Reference to Data.Nested.other" ), ( "src/Main.elm", "Reference to Data.value" ) ] errors
                    ]
                    ()
        , test "should provide the AST through getModuleByPath" <|
            \() ->
                project addLazily
                    |> Project.getModuleByPath "src/Data.elm"
                    |> Maybe.map (\module_ -> ( module_.moduleName, List.length module_.ast.declarations ))
                    |> Expect.equal (Just ( [ "Data" ], 1 ))
        , test "should use the new module when it replaces an existing one" <|
            \() ->
                project addLazily
                    |> addLazily { path = "src/Main.elm", source = """module Main exposing (main)
import Data
main = 1
""" }
                    |> review
                    |> Expect.equal []
        ]


project : ({ path : String, source : String } -> Project -> Project) -> Project
project addModule =
    List.foldl addModule
        Project.new
        [ { path = "src/Main.elm", source = """module Main exposing (main)
import Data exposing (..)
import Data.Nested as Nested
main = value + Nested.other
""" }
        , { path = "src/Data.elm", source = """module Data exposing (..)
import Data.Nested
value = 1
""" }
        , { path = "src/Data/Nested.elm", source = """module Data.Nested exposing (other)
other = 2
""" }
        ]


addEagerly : { path : String, source : String } -> Project -> Project
addEagerly { path, source } =
    Project.addParsedModule { path = path, source = source, ast = parse source }


addLazily : { path : String, source : String } -> Project -> Project
addLazily { path, source } =
    let
        ast : File
        ast =
            parse source
    in
    Project.addLazilyParsedModule
        { path = path
        , source = source
        , moduleName = Module.moduleName (Node.value ast.moduleDefinition)
        , importedModules = List.map (\(Node _ { moduleName }) -> Node.value moduleName) ast.imports
        , ast = \() -> parse source
        }


parse : String -> File
parse source =
    case Elm.Parser.parseToFile source of
        Ok ast ->
            ast

        Err _ ->
            { moduleDefinition =
                Node Range.empty
                    (Module.NormalModule
                        { moduleName = Node Range.empty [ "FailedToParse" ]
                        , exposingList = Node Range.empty (Exposing.All Range.empty)
                        }
                    )
            , imports = []
            , declarations = []
            , comments = []
            }


review : Project -> List ( String, String )
review project_ =
    (Rule.reviewV3 ReviewOptions.defaults [ rule ] project_).errors
        |> List.map (\error -> ( Rule.errorFilePath error, Rule.errorMessage error ))
        |> List.sort


rule : Rule
rule =
    Rule.newModuleRuleSchemaUsingContextCreator "ReportReferences" contextCreator
        |> Rule.withExpressionEnterVisitor expressionVisitor
        |> Rule.fromModuleRuleSchema


contextCreator : Rule.ContextCreator () { lookupTable : ModuleNameLookupTable }
contextCreator =
    Rule.initContextCreator (\lookupTable () -> { lookupTable = lookupTable })
        |> Rule.withModuleNameLookupTable


expressionVisitor : Node Expression -> { lookupTable : ModuleNameLookupTable } -> ( List (Error {}), { lookupTable : ModuleNameLookupTable } )
expressionVisitor node context =
    case Node.value node of
        Expression.FunctionOrValue _ name ->
            case ModuleNameLookupTable.moduleNameFor context.lookupTable node of
                Just ((_ :: _) as moduleName) ->
                    ( [ Rule.error
                            { message = "Reference to " ++ String.join "." moduleName ++ "." ++ name
                            , details = [ "Details" ]
                            }
                            (Node.range node)
                      ]
                    , context
                    )

                _ ->
                    ( [], context )

        _ ->
            ( [], context )
