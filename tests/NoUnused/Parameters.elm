module NoUnused.Parameters exposing (rule)

{-| Report parameters that are not used.

@docs rule

-}

import Array exposing (Array)
import Dict exposing (Dict)
import Elm.Syntax.Declaration as Declaration
import Elm.Syntax.Expression as Expression exposing (Expression)
import Elm.Syntax.ModuleName exposing (ModuleName)
import Elm.Syntax.Node as Node exposing (Node(..))
import Elm.Syntax.Pattern as Pattern exposing (Pattern)
import Elm.Syntax.Range as Range exposing (Location, Range)
import Elm.Syntax.Signature exposing (Signature)
import Elm.Syntax.TypeAnnotation exposing (TypeAnnotation)
import List.Extra
import NoUnused.NonemptyList as NonemptyList exposing (Nonempty)
import NoUnused.Parameters.ParameterPath as ParameterPath exposing (Nesting, Path)
import Review.Fix as Fix exposing (Fix)
import Review.ModuleNameLookupTable as ModuleNameLookupTable exposing (ModuleNameLookupTable)
import Review.Resources.Binding as Binding
import Review.Resources.Reference as Reference exposing (Reference)
import Review.Resources.Scope as Scope exposing (Scope)
import Review.Resources.ScopeOrigin as ScopeOrigin
import Review.Resources.ScopeProvider as ScopeProvider exposing (ScopeProvider)
import Review.Rule as Rule exposing (FixV2, ModuleKey, Rule)
import Set exposing (Set)


{-| Report parameters that are not used.

🔧 Running with `--fix` will automatically remove some of the reported errors.

    config =
        [ NoUnused.Parameters.rule
        ]

This rule looks within function arguments, let functions and lambdas to find any values that are unused. It will report any parameters that are not used.


## Fixes for lambdas

We're only offering fixes for lambdas here because we believe unused parameters in functions are a code smell that should be refactored.


## Fail

Value `number` is not used:

    add1 number =
        1

The rule will also report parameters that are only used to be passed again to the containing recursive function:

    last list unused =
        case list of
            [] ->
                Nothing

            [ a ] ->
                Just a

            _ :: rest ->
                last rest unused


## Success

    add1 number =
        number + 1


## Automatic fixes

When possible, the rule will automatically remove function arguments from the declaration and call sites

    -- Before
    someFunction : Int -> Int -> Int
    someFunction used unused =
        used + 1

    two =
        someFunction 1 10

    -- After
    someFunction : Int -> Int
    someFunction used =
        used + 1

    two =
        someFunction 1

Also for fields and tuple values inside parameters, such as:

    -- Before
    someFunction : { unused : Int, used : Int } -> Int
    someFunction { unused, used } =
        otherFunction used

    a =
        someFunction { unused = 1, used = 2 }

    -- After
    someFunction : { used : b } -> b
    someFunction { used } =
        otherFunction used

    a =
        someFunction { used = 2 }

When fixing the calls is not possible, a fix will be made to ignore the argument (by replacing it by `_` for instance.
`_` arguments will only be reported if they're automatically fixable, otherwise they will be ignored.


## Try it out

You can try this rule out by running the following command:

```bash
elm-review --template jfmengels/elm-review-unused/example --rules NoUnused.Parameters
```

-}
rule : Rule
rule =
    Rule.newProjectRuleSchema "NoUnused.Parameters" initialContext
        |> Rule.withModuleVisitor moduleVisitor
        |> Rule.withModuleContextWithErrors
            { fromProjectToModule = fromProjectToModule
            , fromModuleToProject = fromModuleToProject
            , foldProjectContexts = foldProjectContexts
            }
        |> Rule.withFinalProjectEvaluation finalEvaluation
        |> Rule.withContextFromImportedModules
        |> Rule.providesFixesForProjectRule
        |> Rule.fromProjectRuleSchema


moduleVisitor : Rule.ModuleRuleSchema schemaState ModuleContext -> Rule.ModuleRuleSchema { schemaState | hasAtLeastOneVisitor : () } ModuleContext
moduleVisitor schema =
    schema
        |> Rule.withExpressionEnterVisitor (\node context -> ( [], expressionEnterVisitor node context ))
        |> Rule.withScopeVisitor scopeVisitor
        |> Rule.withScopeExitVisitor scopeExitVisitor



--- CONTEXT


type alias ProjectContext =
    { toReport : Dict ModuleName { key : ModuleKey, args : List ArgumentToReport }
    , functionCallsWithArguments : Dict ( ModuleName, FunctionName ) (List { key : ModuleKey, isFileFixable : Bool, callSites : List CallSite })
    }


type alias CallSite =
    { fnNameEnd : Location
    , arguments : Array (Node Expression)
    }


initialContext : ProjectContext
initialContext =
    { toReport = Dict.empty
    , functionCallsWithArguments = Dict.empty
    }


type alias ModuleContext =
    { lookupTable : ModuleNameLookupTable
    , exposed : Dict String Bool
    , scopes : Nonempty CustomScope
    , toReportLater : List ArgumentToReport
    , recursiveFunctions : Dict FunctionName FunctionArgs
    , functionCallsWithArguments : Dict FunctionName (List CallSite)
    , functionCallsWithArgumentsForOtherModules : Dict ( ModuleName, FunctionName ) (List CallSite)
    , locationsToIgnoreFunctionCalls : List Location
    , functionsFromOtherModulesToFix : Set ( ModuleName, FunctionName )
    , topLevelExpressions : List (Node Expression)
    }


type alias CustomScope =
    { functionName : FunctionName
    , declared : List Declared
    , functionsDeclaredInSubScope : Set String
    , used : Set String
    , usedRecursively : Set FunctionName
    , toReport : List ArgumentToReport
    , locationsToIgnoreForFunctionCalls : List Location
    }


type alias FunctionName =
    String


type alias ArgumentToReport =
    { functionName : FunctionName
    , path : Path
    , details : { message : String, details : List String }
    , range : Range
    , backupWhenFixImpossible : BackupWhenFixImpossible
    }


type BackupWhenFixImpossible
    = ApplyFix (List Fix)
    | ReportButDontFix
    | DontReport


type alias Declared =
    { name : String
    , range : Range
    , kind : Kind
    , source : Source
    , path : Path
    , tryToRemoveArg : Bool
    , toIgnoredFix : List Fix
    , backupWhenFixImpossible : BackupWhenFixImpossible
    }


type alias LocationsToIgnore =
    Dict String (List Range)


type alias FunctionArgs =
    Dict Int String


type Kind
    = Parameter
    | Alias
    | TupleWithoutVariables


type Source
    = NamedFunction
    | Lambda


fromProjectToModule : Rule.ContextCreator ProjectContext ModuleContext
fromProjectToModule =
    Rule.initContextCreator
        (\lookupTable ast { exposed } projectContext ->
            { lookupTable = lookupTable
            , exposed = exposed
            , scopes =
                NonemptyList.fromElement
                    { functionName = "root"
                    , declared = []
                    , functionsDeclaredInSubScope = Set.empty
                    , used = Set.empty
                    , usedRecursively = Set.empty
                    , toReport = []
                    , locationsToIgnoreForFunctionCalls = []
                    }
            , toReportLater = []
            , recursiveFunctions = Dict.empty
            , functionCallsWithArguments = Dict.empty
            , functionCallsWithArgumentsForOtherModules = Dict.empty
            , locationsToIgnoreFunctionCalls = []
            , functionsFromOtherModulesToFix =
                Dict.foldl
                    (\moduleName { args } set ->
                        List.foldl (\{ functionName } setAcc -> Set.insert ( moduleName, functionName ) setAcc) set args
                    )
                    Set.empty
                    projectContext.toReport
            , topLevelExpressions =
                List.filterMap
                    (\(Node _ decl) ->
                        case decl of
                            Declaration.FunctionDeclaration { declaration } ->
                                Just (Node.value declaration).expression

                            _ ->
                                Nothing
                    )
                    ast.declarations
            }
        )
        |> Rule.withModuleNameLookupTable
        |> Rule.withFullAst
        |> Rule.withExposed


fromModuleToProject : Rule.ContextCreator ModuleContext ( List (Rule.Error {}), ProjectContext )
fromModuleToProject =
    Rule.initContextCreator
        (\moduleName moduleKey isModuleExposed_ { exposed } isFileIgnored isFileFixable moduleContext ->
            let
                isModuleExposed : Bool
                isModuleExposed =
                    Maybe.withDefault False isModuleExposed_
            in
            if isFileIgnored then
                ( []
                , { toReport = Dict.empty
                  , functionCallsWithArguments =
                        List.foldl
                            (\arg functionCallsWithArguments ->
                                if isModuleExposed || not (Dict.member arg.functionName exposed) then
                                    functionCallsWithArguments

                                else
                                    case Dict.get arg.functionName moduleContext.functionCallsWithArguments of
                                        Just callSites ->
                                            insertInDictList
                                                ( moduleName, arg.functionName )
                                                { key = moduleKey, isFileFixable = isFileFixable, callSites = callSites }
                                                functionCallsWithArguments

                                        Nothing ->
                                            functionCallsWithArguments
                            )
                            (Dict.map (\_ callSites -> [ { key = moduleKey, isFileFixable = isFileFixable, callSites = callSites } ]) moduleContext.functionCallsWithArgumentsForOtherModules)
                            (NonemptyList.head moduleContext.scopes).toReport
                  }
                )

            else
                let
                    { errors, toReport, functionCallsWithArguments } =
                        List.foldl
                            (\arg acc ->
                                if Dict.member arg.functionName exposed then
                                    if isModuleExposed then
                                        let
                                            newErrors : List (Rule.Error {})
                                            newErrors =
                                                case arg.backupWhenFixImpossible of
                                                    ApplyFix edits ->
                                                        Rule.errorWithFix arg.details arg.range edits :: acc.errors

                                                    ReportButDontFix ->
                                                        Rule.error arg.details arg.range :: acc.errors

                                                    DontReport ->
                                                        acc.errors
                                        in
                                        { errors = newErrors
                                        , toReport = acc.toReport
                                        , functionCallsWithArguments = acc.functionCallsWithArguments
                                        }

                                    else
                                        { errors = acc.errors
                                        , toReport = arg :: acc.toReport
                                        , functionCallsWithArguments =
                                            case Dict.get arg.functionName moduleContext.functionCallsWithArguments of
                                                Just callSites ->
                                                    insertInDictList
                                                        ( moduleName, arg.functionName )
                                                        { key = moduleKey, isFileFixable = isFileFixable, callSites = callSites }
                                                        acc.functionCallsWithArguments

                                                Nothing ->
                                                    acc.functionCallsWithArguments
                                        }

                                else
                                    { errors = List.Extra.maybeCons (reportError moduleContext.functionCallsWithArguments arg) acc.errors
                                    , toReport = acc.toReport
                                    , functionCallsWithArguments = acc.functionCallsWithArguments
                                    }
                            )
                            { errors = []
                            , toReport = []
                            , functionCallsWithArguments =
                                Dict.map
                                    (\_ callSites -> [ { key = moduleKey, isFileFixable = isFileFixable, callSites = callSites } ])
                                    moduleContext.functionCallsWithArgumentsForOtherModules
                            }
                            (NonemptyList.head moduleContext.scopes).toReport
                in
                ( errors
                , { toReport = Dict.singleton moduleName { key = moduleKey, args = toReport }
                  , functionCallsWithArguments = functionCallsWithArguments
                  }
                )
        )
        |> Rule.withModuleName
        |> Rule.withModuleKey
        |> Rule.withIsModuleExposed
        |> Rule.withExposed
        |> Rule.withIsFileIgnored
        |> Rule.withIsFileFixable


foldProjectContexts : ProjectContext -> ProjectContext -> ProjectContext
foldProjectContexts newContext previousContext =
    { toReport = Dict.union newContext.toReport previousContext.toReport
    , functionCallsWithArguments = mergeFunctionCallsWithArguments previousContext.functionCallsWithArguments newContext.functionCallsWithArguments
    }


mergeFunctionCallsWithArguments :
    Dict ( ModuleName, FunctionName ) (List { key : ModuleKey, isFileFixable : Bool, callSites : List CallSite })
    -> Dict ( ModuleName, FunctionName ) (List { key : ModuleKey, isFileFixable : Bool, callSites : List CallSite })
    -> Dict ( ModuleName, FunctionName ) (List { key : ModuleKey, isFileFixable : Bool, callSites : List CallSite })
mergeFunctionCallsWithArguments new previous =
    Dict.foldl
        (\key newDict acc ->
            case Dict.get key acc of
                Just previousList ->
                    Dict.insert key (newDict ++ previousList) acc

                Nothing ->
                    Dict.insert key newDict acc
        )
        previous
        new


finalEvaluation : ProjectContext -> List (Rule.Error scope)
finalEvaluation projectContext =
    Dict.foldl
        (\moduleName { key, args } acc ->
            List.filterMap
                (\arg ->
                    let
                        toError : List FixV2 -> Maybe (Rule.Error scope)
                        toError fixes =
                            Rule.errorForModule key arg.details arg.range
                                |> Rule.withFixesV2 fixes
                                |> Just
                    in
                    case
                        Dict.get ( moduleName, arg.functionName ) projectContext.functionCallsWithArguments
                            |> Maybe.withDefault []
                            |> (\callSitesPerFile ->
                                    case ParameterPath.fixDeclaration arg.path of
                                        Just edits ->
                                            edits
                                                |> List.map Fix.removeRange
                                                |> Rule.editModule key
                                                |> List.singleton
                                                |> applyFixesAcrossModules arg callSitesPerFile

                                        Nothing ->
                                            Nothing
                               )
                    of
                        Just edits ->
                            toError edits

                        Nothing ->
                            case arg.backupWhenFixImpossible of
                                ReportButDontFix ->
                                    toError []

                                DontReport ->
                                    Nothing

                                ApplyFix edits ->
                                    toError [ Rule.editModule key edits ]
                )
                args
                ++ acc
        )
        []
        projectContext.toReport


applyFixesAcrossModules : ArgumentToReport -> List { key : ModuleKey, isFileFixable : Bool, callSites : List CallSite } -> List FixV2 -> Maybe (List FixV2)
applyFixesAcrossModules arg callSitesPerFile fixesSoFar =
    case callSitesPerFile of
        [] ->
            Just fixesSoFar

        { key, isFileFixable, callSites } :: rest ->
            if isFileFixable then
                case addArgumentToRemove arg.path.index (List.reverse arg.path.nesting) callSites [] of
                    Nothing ->
                        Nothing

                    Just rangesToRemove ->
                        applyFixesAcrossModules
                            arg
                            rest
                            (Rule.editModule key (List.map Fix.removeRange rangesToRemove) :: fixesSoFar)

            else
                Nothing


scopeVisitor : { s | scopeProvider : ScopeProvider, child : Scope, node : Node Expression } -> ModuleContext -> ( List (Rule.Error {}), ModuleContext )
scopeVisitor { scopeProvider, child, node } context =
    case Scope.origin child of
        ScopeOrigin.Lambda (Node range { args }) ->
            let
                declared : List Declared
                declared =
                    findDeclared "dummy lambda" Lambda { row = range.start.row, column = range.start.column + 1 } args Nothing
                        |> List.concat

                isUsed : String -> Bool
                isUsed =
                    isUsedPredicate scopeProvider child

                used : Set String
                used =
                    List.foldl
                        (\d set ->
                            if d.name /= "" && isUsed d.name then
                                Set.insert d.name set

                            else
                                set
                        )
                        Set.empty
                        declared
            in
            report
                { context
                    | scopes =
                        NonemptyList.cons
                            { functionName = "dummy lambda"
                            , declared = declared
                            , functionsDeclaredInSubScope = Set.empty
                            , used = used
                            , usedRecursively = Set.empty
                            , toReport = []
                            , locationsToIgnoreForFunctionCalls = []
                            }
                            context.scopes
                }

        ScopeOrigin.Function (Node _ f) _ ->
            let
                declaration : Expression.FunctionImplementation
                declaration =
                    Node.value f.declaration
            in
            if List.isEmpty declaration.arguments then
                ( [], context )

            else
                let
                    (Node functionNameRange functionName) =
                        declaration.name

                    declared : List (List Declared)
                    declared =
                        findDeclared
                            functionName
                            NamedFunction
                            functionNameRange.end
                            declaration.arguments
                            (Maybe.map (\(Node _ { typeAnnotation }) -> typeAnnotation) f.signature)

                    functionCallArguments : List ( Bool, Array (Node Expression) )
                    functionCallArguments =
                        referencesToName scopeProvider child functionName
                            |> List.map Reference.range
                            |> List.map
                                (\refRange ->
                                    ( isInside refRange.start (Node.range declaration.expression)
                                    , findFunctionCallArguments refRange [] context.topLevelExpressions
                                        |> Array.fromList
                                    )
                                )

                    recursiveFunctionCallArguments : List (Array (Node Expression))
                    recursiveFunctionCallArguments =
                        List.filterMap
                            (\( insideDeclaration, calls ) ->
                                if insideDeclaration then
                                    Just calls

                                else
                                    Nothing
                            )
                            functionCallArguments

                    { reportLater, reportNow } =
                        List.foldl
                            (\({ name, path } as declaredElement) acc ->
                                if name == "" then
                                    acc

                                else
                                    case referencesToName scopeProvider child name of
                                        [] ->
                                            -- Entirely unused
                                            if declaredElement.tryToRemoveArg then
                                                if context.moduleIsExposed && Dict.member functionName context.exposed then
                                                    let
                                                        error : ArgumentToReport
                                                        error =
                                                            { functionName = functionName
                                                            , details = errorsDetails declaredElement
                                                            , path = declaredElement.path
                                                            , range = declaredElement.range
                                                            , backupWhenFixImpossible = declaredElement.backupWhenFixImpossible
                                                            }
                                                    in
                                                    { reportLater = error :: acc.reportLater
                                                    , reportNow = acc.reportNow
                                                    }

                                                else
                                                    let
                                                        callSites : List CallSite
                                                        callSites =
                                                            List.map
                                                                (\( _, calls ) ->
                                                                    { fnNameEnd = functionNameRange.end, arguments = calls }
                                                                )
                                                                functionCallArguments

                                                        maybeError : Maybe (Rule.Error {})
                                                        maybeError =
                                                            reportError2
                                                                callSites
                                                                { functionName = functionName
                                                                , details = errorsDetails declaredElement
                                                                , path = declaredElement.path
                                                                , range = declaredElement.range
                                                                , backupWhenFixImpossible = declaredElement.backupWhenFixImpossible
                                                                }
                                                    in
                                                    case maybeError of
                                                        Just error ->
                                                            { reportLater = acc.reportLater
                                                            , reportNow = error :: acc.reportNow
                                                            }

                                                        Nothing ->
                                                            acc

                                            else
                                                let
                                                    error : Rule.Error {}
                                                    error =
                                                        Rule.errorWithFix (errorsDetails declaredElement) declaredElement.range declaredElement.toIgnoredFix
                                                in
                                                { reportLater = acc.reportLater
                                                , reportNow = error :: acc.reportNow
                                                }

                                        (_ :: _) as references ->
                                            if isUsedRecursively recursiveFunctionCallArguments path references then
                                                -- If variable was used only as a recursive argument
                                                if declaredElement.path.hasOnlyOneArgument then
                                                    -- If variable is the sole argument
                                                    -- TODO Check there are no lambdas/functions between the two that would NOT trigger a compiler error
                                                    acc

                                                else
                                                    recursiveParameterError functionName declaredElement
                                                        |> accumulate acc

                                            else
                                                acc
                            )
                            { reportLater = context.toReportLater
                            , reportNow = []
                            }
                            (List.concat declared)
                in
                ( reportNow
                , { lookupTable = context.lookupTable
                  , exposed = context.exposed
                  , scopes =
                        NonemptyList.cons
                            { functionName = functionName
                            , declared = []
                            , functionsDeclaredInSubScope = Set.empty
                            , used = Set.empty
                            , usedRecursively = Set.empty
                            , toReport = reportLater
                            , locationsToIgnoreForFunctionCalls = []
                            }
                            context.scopes
                  , toReportLater = reportLater
                  , recursiveFunctions = Dict.empty
                  , functionCallsWithArguments = context.functionCallsWithArguments
                  , functionCallsWithArgumentsForOtherModules = context.functionCallsWithArgumentsForOtherModules
                  , functionsFromOtherModulesToFix = context.functionsFromOtherModulesToFix
                  , locationsToIgnoreFunctionCalls = context.locationsToIgnoreFunctionCalls
                  , topLevelExpressions = context.topLevelExpressions
                  }
                )

        ScopeOrigin.LetBlock _ ->
            ( []
            , { context
                | scopes =
                    NonemptyList.cons
                        { functionName = "$"
                        , declared = []
                        , functionsDeclaredInSubScope = Set.empty
                        , used = Set.empty
                        , usedRecursively = Set.empty
                        , toReport = []
                        , locationsToIgnoreForFunctionCalls = []
                        }
                        context.scopes
              }
            )

        ScopeOrigin.CaseBranch _ ->
            ( [], context )

        ScopeOrigin.TopLevel ->
            ( [], context )


scopeExitVisitor : { s | scopeProvider : ScopeProvider, child : Scope, node : Node Expression } -> ModuleContext -> ( List (Rule.Error {}), ModuleContext )
scopeExitVisitor { scopeProvider, child, node } context =
    case Scope.origin child of
        ScopeOrigin.Lambda _ ->
            ( [], context )

        ScopeOrigin.Function _ ScopeOrigin.TopLevelFunction ->
            report context

        ScopeOrigin.Function (Node _ { declaration }) ScopeOrigin.LetFunction ->
            if List.isEmpty (Node.value declaration).arguments then
                ( [], context )

            else
                report context

        ScopeOrigin.LetBlock _ ->
            report context

        ScopeOrigin.CaseBranch _ ->
            ( [], context )

        ScopeOrigin.TopLevel ->
            ( [], context )


isUsedPredicate : ScopeProvider -> Scope -> String -> Bool
isUsedPredicate scopeProvider scope =
    \name ->
        case Scope.valueBinding scope name of
            Just binding ->
                case ScopeProvider.valueReferences scopeProvider (Binding.id binding) of
                    [] ->
                        False

                    _ :: _ ->
                        True

            Nothing ->
                True


referencesToName : ScopeProvider -> Scope -> String -> List Reference
referencesToName scopeProvider scope name =
    case Scope.valueBinding scope name of
        Just binding ->
            ScopeProvider.valueReferences scopeProvider (Binding.id binding)

        Nothing ->
            []


isUsedRecursively : List (Array (Node Expression)) -> Path -> List Reference -> Bool
isUsedRecursively recursiveFunctionCallArguments path references =
    let
        -- TODO Optimize computation
        locationsToIgnoreForRecursiveArguments : Maybe (List (Node Expression))
        locationsToIgnoreForRecursiveArguments =
            recursiveFunctionCallArguments
                |> List.map (Array.get path.index)
                |> onlyJusts
    in
    case locationsToIgnoreForRecursiveArguments of
        Nothing ->
            False

        Just locationsToIgnore ->
            List.all
                (\ref ->
                    let
                        refRange : Range
                        refRange =
                            Reference.range ref
                    in
                    List.any (\(Node range _) -> isInside refRange.start range) locationsToIgnore
                )
                references


onlyJusts : List (Maybe a) -> Maybe (List a)
onlyJusts list =
    onlyJustsHelp list []


onlyJustsHelp : List (Maybe a) -> List a -> Maybe (List a)
onlyJustsHelp list acc =
    case list of
        [] ->
            Just acc

        (Just a) :: rest ->
            onlyJustsHelp rest (a :: acc)

        Nothing :: _ ->
            Nothing


isInside : Location -> Range -> Bool
isInside target range =
    (Range.compareLocations target range.start /= LT)
        && (Range.compareLocations target range.end /= GT)


getArgNamesHelp : List (List Declared) -> Int -> FunctionArgs -> FunctionArgs
getArgNamesHelp declared index acc =
    case declared of
        [] ->
            acc

        args :: restOfDeclared ->
            let
                newAcc : Dict Int String
                newAcc =
                    case args of
                        [ arg ] ->
                            Dict.insert index arg.name acc

                        _ ->
                            acc
            in
            getArgNamesHelp restOfDeclared (index + 1) newAcc


getParametersFromPatterns : ParameterPath.Path -> Location -> Source -> Node Pattern -> List Declared
getParametersFromPatterns path previousEnd source (Node range node) =
    case node of
        Pattern.ParenthesizedPattern pattern ->
            getParametersFromPatterns path previousEnd source pattern

        Pattern.VarPattern name ->
            let
                ignoreFix : List Fix
                ignoreFix =
                    [ Fix.replaceRangeBy range "_" ]
            in
            [ { name = name
              , range = range
              , kind = Parameter
              , tryToRemoveArg = True
              , toIgnoredFix = ignoreFix
              , path = path
              , source = source
              , backupWhenFixImpossible = ApplyFix ignoreFix
              }
            ]

        Pattern.AllPattern ->
            if List.isEmpty path.nesting && source == NamedFunction then
                [ { name = "_"
                  , range = range
                  , kind = Parameter
                  , tryToRemoveArg = True
                  , toIgnoredFix = []
                  , path = path
                  , source = source
                  , backupWhenFixImpossible = DontReport
                  }
                ]

            else
                []

        Pattern.AsPattern pattern asName ->
            getParametersFromAsPattern path previousEnd source pattern asName

        Pattern.RecordPattern fields ->
            case fields of
                [ Node fieldRange fieldName ] ->
                    [ { name = fieldName
                      , range = fieldRange
                      , kind = Parameter
                      , tryToRemoveArg = not path.isUnderAlias
                      , toIgnoredFix = [ Fix.replaceRangeBy range "_" ]
                      , path = path
                      , source = source
                      , backupWhenFixImpossible = ReportButDontFix
                      }
                    ]

                _ ->
                    getParametersFromRecordPattern path source fields Nothing []

        Pattern.TuplePattern patterns ->
            let
                parametersFromPatterns : List Declared
                parametersFromPatterns =
                    patterns
                        |> List.indexedMap
                            (\tupleIndex pattern ->
                                getParametersFromPatterns
                                    (ParameterPath.inTuple tupleIndex path)
                                    previousEnd
                                    source
                                    pattern
                            )
                        |> List.concat
            in
            if List.isEmpty parametersFromPatterns && List.all isPatternWildCard patterns then
                [ { name = ""
                  , range = range
                  , kind = TupleWithoutVariables
                  , tryToRemoveArg = True
                  , toIgnoredFix = [ Fix.replaceRangeBy range "_" ]
                  , path = path
                  , source = source
                  , backupWhenFixImpossible = ReportButDontFix
                  }
                ]

            else
                parametersFromPatterns

        Pattern.NamedPattern _ patterns ->
            patterns
                |> List.concatMap
                    (\pattern ->
                        getParametersFromPatterns
                            (ParameterPath.inNamedPattern path)
                            previousEnd
                            source
                            pattern
                    )

        _ ->
            []


getParametersFromRecordPattern : Path -> Source -> List (Node String) -> Maybe Location -> List Declared -> List Declared
getParametersFromRecordPattern path source fields previousEnd acc =
    case fields of
        [] ->
            acc

        (Node fieldRange fieldName) :: rest ->
            let
                subPath : Path
                subPath =
                    ParameterPath.inRecord fieldName path

                removeRange : Range
                removeRange =
                    case previousEnd of
                        Just previousEnd_ ->
                            { start = previousEnd_, end = fieldRange.end }

                        Nothing ->
                            case rest of
                                (Node next _) :: _ ->
                                    { start = fieldRange.start, end = next.start }

                                [] ->
                                    { start = fieldRange.start, end = fieldRange.end }

                parameter : Declared
                parameter =
                    { name = fieldName
                    , range = fieldRange
                    , kind = Parameter
                    , tryToRemoveArg = not path.isUnderAlias
                    , toIgnoredFix = [ Fix.removeRange removeRange ]
                    , path = subPath
                    , source = source
                    , backupWhenFixImpossible = ApplyFix [ Fix.removeRange removeRange ]
                    }
            in
            getParametersFromRecordPattern
                path
                source
                rest
                (Just fieldRange.end)
                (parameter :: acc)


getParametersFromAsPattern : Path -> Location -> Source -> Node Pattern -> Node String -> List Declared
getParametersFromAsPattern path previousEnd source ((Node patternRange _) as pattern) (Node asRange asName) =
    let
        parametersFromPatterns : List Declared
        parametersFromPatterns =
            getParametersFromPatterns (ParameterPath.inAlias path) previousEnd source pattern

        asParameter : Declared
        asParameter =
            { name = asName
            , range = asRange
            , kind = Alias
            , tryToRemoveArg = False
            , toIgnoredFix = [ Fix.removeRange { start = patternRange.end, end = asRange.end } ]
            , path = path
            , source = source
            , backupWhenFixImpossible = ReportButDontFix
            }
    in
    asParameter :: parametersFromPatterns


isPatternWildCard : Node Pattern -> Bool
isPatternWildCard (Node _ node) =
    case node of
        Pattern.ParenthesizedPattern pattern ->
            isPatternWildCard pattern

        Pattern.AllPattern ->
            True

        _ ->
            False



-- EXPRESSION ENTER VISITOR


expressionEnterVisitor : Node Expression -> ModuleContext -> ModuleContext
expressionEnterVisitor (Node range node) context =
    case node of
        Expression.FunctionOrValue _ name ->
            registerFunctionCallReference name range [] context

        Expression.Application ((Node fnRange (Expression.FunctionOrValue _ fnName)) :: arguments) ->
            registerFunctionCallReference fnName fnRange arguments context

        Expression.OperatorApplication "|>" _ (Node { start } lastArg) (Node applicationRange (Expression.Application ((Node fnRange (Expression.FunctionOrValue _ fnName)) :: arguments))) ->
            registerFunctionCallReference
                fnName
                fnRange
                (arguments ++ [ Node { start = start, end = applicationRange.start } lastArg ])
                context

        Expression.OperatorApplication "|>" _ (Node { start } lastArg) (Node fnRange (Expression.FunctionOrValue _ fnName)) ->
            registerFunctionCallReference
                fnName
                fnRange
                [ Node { start = start, end = fnRange.start } lastArg ]
                context

        Expression.OperatorApplication "<|" _ (Node applicationRange (Expression.Application ((Node fnRange (Expression.FunctionOrValue _ fnName)) :: arguments))) (Node { end } lastArg) ->
            registerFunctionCallReference
                fnName
                fnRange
                (arguments ++ [ Node { start = applicationRange.end, end = end } lastArg ])
                context

        Expression.OperatorApplication "<|" _ (Node fnRange (Expression.FunctionOrValue _ fnName)) (Node { end } lastArg) ->
            registerFunctionCallReference
                fnName
                fnRange
                [ Node { start = fnRange.end, end = end } lastArg ]
                context

        _ ->
            context


registerFunctionCallReference : FunctionName -> Range -> List (Node Expression) -> ModuleContext -> ModuleContext
registerFunctionCallReference fnName fnRange arguments context =
    if isVariableOrFunctionName fnName && not (List.member fnRange.start context.locationsToIgnoreFunctionCalls) then
        case ModuleNameLookupTable.moduleNameAt context.lookupTable fnRange of
            Just [] ->
                let
                    functionCallsWithArguments : Dict FunctionName (List CallSite)
                    functionCallsWithArguments =
                        insertInDictList
                            fnName
                            { fnNameEnd = fnRange.end, arguments = Array.fromList arguments }
                            context.functionCallsWithArguments
                in
                { context
                    | locationsToIgnoreFunctionCalls = fnRange.start :: context.locationsToIgnoreFunctionCalls
                    , functionCallsWithArguments = functionCallsWithArguments
                }

            Just moduleName ->
                registerExternalFunctionReference moduleName
                    fnName
                    fnRange
                    arguments
                    { context | locationsToIgnoreFunctionCalls = fnRange.start :: context.locationsToIgnoreFunctionCalls }

            Nothing ->
                context

    else
        context


registerExternalFunctionReference : ModuleName -> FunctionName -> Range -> List (Node Expression) -> ModuleContext -> ModuleContext
registerExternalFunctionReference moduleName fnName fnRange arguments context =
    let
        key : ( ModuleName, FunctionName )
        key =
            ( moduleName, fnName )
    in
    if Set.member key context.functionsFromOtherModulesToFix then
        let
            functionCallsWithArgumentsForOtherModules : Dict ( ModuleName, FunctionName ) (List CallSite)
            functionCallsWithArgumentsForOtherModules =
                insertInDictList
                    key
                    { fnNameEnd = fnRange.end, arguments = Array.fromList arguments }
                    context.functionCallsWithArgumentsForOtherModules
        in
        { context | functionCallsWithArgumentsForOtherModules = functionCallsWithArgumentsForOtherModules }

    else
        context


ignoreLocationsForRecursiveArguments : FunctionArgs -> List (Node Expression) -> Int -> LocationsToIgnore -> LocationsToIgnore
ignoreLocationsForRecursiveArguments fnArgs nodes index acc =
    case nodes of
        [] ->
            acc

        (Node range _) :: rest ->
            let
                newAcc : LocationsToIgnore
                newAcc =
                    case Dict.get index fnArgs of
                        Just argName ->
                            insertInDictList argName range acc

                        Nothing ->
                            acc
            in
            ignoreLocationsForRecursiveArguments fnArgs rest (index + 1) newAcc


isVariableOrFunctionName : String -> Bool
isVariableOrFunctionName name =
    case name |> String.slice 0 1 |> String.toList |> List.head of
        Just firstChar ->
            Char.isLower firstChar

        Nothing ->
            False


mergeScopes : CustomScope -> List ArgumentToReport -> Nonempty CustomScope -> Nonempty CustomScope
mergeScopes subScope toReport scopes =
    NonemptyList.mapHead
        (\scope ->
            { scope
                | toReport = toReport ++ scope.toReport
                , functionsDeclaredInSubScope = List.foldl (\arg set -> Set.insert arg.path.functionName set) scope.functionsDeclaredInSubScope subScope.declared
            }
        )
        scopes


report : ModuleContext -> ( List (Rule.Error {}), ModuleContext )
report context =
    let
        ( headScope, scopes ) =
            NonemptyList.headAndPop context.scopes

        { reportLater, reportNow } =
            List.foldl
                (findErrorsAndVariablesNotPartOfScope headScope)
                { reportLater = [], reportNow = [] }
                headScope.declared
    in
    ( reportErrors context.functionCallsWithArguments headScope.toReport reportNow
    , { context
        | scopes = mergeScopes headScope reportLater scopes
        , functionCallsWithArguments = Set.foldl Dict.remove context.functionCallsWithArguments headScope.functionsDeclaredInSubScope
        , recursiveFunctions = Dict.remove headScope.functionName context.recursiveFunctions
      }
    )


reportErrors : Dict FunctionName (List CallSite) -> List ArgumentToReport -> List (Rule.Error {}) -> List (Rule.Error {})
reportErrors functionCallsWithArguments toReport initialErrors =
    List.foldl
        (\arg errorAcc ->
            case reportError functionCallsWithArguments arg of
                Just error ->
                    error :: errorAcc

                Nothing ->
                    errorAcc
        )
        initialErrors
        toReport


reportError : Dict FunctionName (List CallSite) -> ArgumentToReport -> Maybe (Rule.Error {})
reportError functionCallsWithArguments ({ functionName, details, path, range } as arg) =
    case
        ParameterPath.fixDeclaration path
            |> Maybe.andThen
                (\edits ->
                    case Dict.get functionName functionCallsWithArguments of
                        Nothing ->
                            Just edits

                        Just callArgumentList ->
                            addArgumentToRemove path.index (List.reverse path.nesting) callArgumentList edits
                )
    of
        Just edits ->
            edits
                |> List.map Fix.removeRange
                |> Rule.errorWithFix details range
                |> Just

        Nothing ->
            reportErrorWithBackup arg


reportError2 : List CallSite -> ArgumentToReport -> Maybe (Rule.Error {})
reportError2 callArgumentList ({ details, path, range } as arg) =
    case
        ParameterPath.fixDeclaration path
            |> Maybe.andThen
                (\edits ->
                    addArgumentToRemove path.index (List.reverse path.nesting) callArgumentList edits
                )
    of
        Just edits ->
            edits
                |> List.map Fix.removeRange
                |> Rule.errorWithFix details range
                |> Just

        Nothing ->
            reportErrorWithBackup arg


reportErrorWithBackup : ArgumentToReport -> Maybe (Rule.Error {})
reportErrorWithBackup arg =
    case arg.backupWhenFixImpossible of
        ReportButDontFix ->
            Just (Rule.error arg.details arg.range)

        DontReport ->
            Nothing

        ApplyFix edits ->
            edits
                |> Rule.errorWithFix arg.details arg.range
                |> Just


addArgumentToRemove : Int -> List Nesting -> List CallSite -> List Range -> Maybe (List Range)
addArgumentToRemove position nesting callSites acc =
    case callSites of
        [] ->
            Just acc

        callSite :: rest ->
            case Array.get position callSite.arguments of
                Just ((Node range _) as node) ->
                    case ParameterPath.fixCall (prettyRemovalRange range position callSite) node nesting acc of
                        Just edits ->
                            addArgumentToRemove position nesting rest edits

                        Nothing ->
                            Nothing

                Nothing ->
                    -- If an argument at that location could not be found, then we can't autofix the issue.
                    Nothing


prettyRemovalRange : Range -> Int -> CallSite -> Range
prettyRemovalRange range position callSite =
    let
        previousEnd : Location
        previousEnd =
            case Array.get (position - 1) callSite.arguments of
                Just (Node { end } _) ->
                    end

                Nothing ->
                    callSite.fnNameEnd
    in
    -- If the call was made with |>, then the constructed range will be negative.
    -- Therefore in that case, simply remove `range` which corresponds to `arg |> `
    case compare previousEnd.row range.end.row of
        LT ->
            { start = previousEnd, end = range.end }

        EQ ->
            if previousEnd.column <= range.end.column then
                { start = previousEnd, end = range.end }

            else
                range

        GT ->
            range


findErrorsAndVariablesNotPartOfScope :
    CustomScope
    -> Declared
    -> { reportLater : List ArgumentToReport, reportNow : List (Rule.Error {}) }
    -> { reportLater : List ArgumentToReport, reportNow : List (Rule.Error {}) }
findErrorsAndVariablesNotPartOfScope scope declared ({ reportLater, reportNow } as acc) =
    if Set.member declared.name scope.usedRecursively then
        -- If variable was used as a recursive argument
        if Set.member declared.name scope.used then
            -- If variable was used somewhere else as well
            acc

        else
        -- If variable was used ONLY as a recursive argument
        if
            declared.path.hasOnlyOneArgument
        then
            acc

        else
            recursiveParameterError scope.functionName declared
                |> accumulate acc

    else if Set.member declared.name scope.used then
        { reportLater = reportLater
        , reportNow = reportNow
        }

    else
        reportParameter (errorsDetails declared) scope.functionName declared
            |> accumulate acc


accumulate :
    { reportLater : List ArgumentToReport, reportNow : List (Rule.Error {}) }
    -> ReportTime
    -> { reportLater : List ArgumentToReport, reportNow : List (Rule.Error {}) }
accumulate { reportLater, reportNow } reportTime =
    case reportTime of
        ReportNow error ->
            { reportLater = reportLater
            , reportNow = error :: reportNow
            }

        ReportLater error ->
            { reportLater = error :: reportLater
            , reportNow = reportNow
            }


insertInDictList : comparable -> value -> Dict comparable (List value) -> Dict comparable (List value)
insertInDictList key value dict =
    let
        previous : List value
        previous =
            Dict.get key dict
                |> Maybe.withDefault []
    in
    Dict.insert key (value :: previous) dict


findDeclared : String -> Source -> Location -> List (Node Pattern) -> Maybe (Node TypeAnnotation) -> List (List Declared)
findDeclared functionName source previousEnd arguments typeAnnotation =
    findDeclaredHelp
        source
        previousEnd
        (ParameterPath.new functionName previousEnd arguments typeAnnotation)
        arguments
        []


findDeclaredHelp : Source -> Location -> Path -> List (Node Pattern) -> List (List Declared) -> List (List Declared)
findDeclaredHelp source previousEnd path arguments acc =
    case arguments of
        [] ->
            List.reverse acc

        ((Node { end } _) as arg) :: remainingArguments ->
            findDeclaredHelp
                source
                end
                (ParameterPath.nextArgument path)
                remainingArguments
                (getParametersFromPatterns path previousEnd source arg :: acc)


type ReportTime
    = ReportNow (Rule.Error {})
    | ReportLater ArgumentToReport


errorsDetails : Declared -> { message : String, details : List String }
errorsDetails { name, kind } =
    case kind of
        Parameter ->
            { message = "Parameter `" ++ name ++ "` is not used"
            , details = [ "You should either use this parameter somewhere, or remove it at the location I pointed at." ]
            }

        Alias ->
            { message = "Pattern alias `" ++ name ++ "` is not used"
            , details = [ "You should either use this parameter somewhere, or remove it at the location I pointed at." ]
            }

        TupleWithoutVariables ->
            { message = "Tuple pattern is not needed"
            , details = [ "You should remove this pattern." ]
            }


reportParameter : { message : String, details : List String } -> FunctionName -> Declared -> ReportTime
reportParameter details functionName arg =
    case arg.source of
        NamedFunction ->
            if arg.tryToRemoveArg then
                ReportLater
                    { functionName = functionName
                    , details = details
                    , path = arg.path
                    , range = arg.range
                    , backupWhenFixImpossible = arg.backupWhenFixImpossible
                    }

            else
                ReportNow (Rule.errorWithFix details arg.range arg.toIgnoredFix)

        Lambda ->
            ReportNow (Rule.errorWithFix details arg.range arg.toIgnoredFix)


recursiveParameterError : String -> Declared -> ReportTime
recursiveParameterError functionName arg =
    let
        details : { message : String, details : List String }
        details =
            { message = "Parameter `" ++ arg.name ++ "` is only used in recursion"
            , details =
                [ "This parameter is only used to be passed as an argument to '" ++ functionName ++ "', but its value is never read or used."
                , "You should either use this parameter somewhere, or remove it at the location I pointed at."
                ]
            }
    in
    case arg.kind of
        Parameter ->
            reportParameter details functionName arg

        _ ->
            Rule.error details arg.range
                |> ReportNow


findFunctionCallArguments : Range -> List (Node Expression) -> List (Node Expression) -> List (Node Expression)
findFunctionCallArguments target parents nodes =
    case nodes of
        [] ->
            []

        ((Node range expr) as node) :: rest ->
            if target == range then
                extractFunctionCallArguments target parents

            else if isInside target.start range then
                findFunctionCallArguments target (node :: parents) (children expr)

            else
                findFunctionCallArguments target parents rest


extractFunctionCallArguments : Range -> List (Node Expression) -> List (Node Expression)
extractFunctionCallArguments target parents =
    case parents of
        [] ->
            []

        (Node parentRange parent) :: rest ->
            case parent of
                Expression.ParenthesizedExpression (Node exprRange _) ->
                    extractFunctionCallArguments exprRange rest

                Expression.Application ((Node range _) :: args) ->
                    if target == range then
                        case findExtraArgument parentRange rest of
                            Just extraArgument ->
                                args ++ [ extraArgument ]

                            Nothing ->
                                args

                    else
                        []

                Expression.OperatorApplication "<|" _ (Node fnRange _) (Node { end } lastArg) ->
                    if target == fnRange then
                        [ Node { start = fnRange.end, end = end } lastArg ]

                    else
                        []

                Expression.OperatorApplication "|>" _ (Node { start } lastArg) (Node fnRange _) ->
                    if target == fnRange then
                        [ Node { start = start, end = fnRange.start } lastArg ]

                    else
                        []

                _ ->
                    []


findExtraArgument : Range -> List (Node Expression) -> Maybe (Node Expression)
findExtraArgument target rest =
    case rest of
        (Node _ (Expression.OperatorApplication "<|" _ (Node fnRange _) (Node { end } lastArg))) :: _ ->
            if target == fnRange then
                Just (Node { start = fnRange.end, end = end } lastArg)

            else
                Nothing

        (Node _ (Expression.OperatorApplication "|>" _ (Node { start } lastArg) (Node fnRange _))) :: _ ->
            if target == fnRange then
                Just (Node { start = start, end = fnRange.start } lastArg)

            else
                Nothing

        _ ->
            Nothing


children : Expression -> List (Node Expression)
children expression =
    case expression of
        Expression.Application expressions ->
            expressions

        Expression.OperatorApplication "<|" _ left right ->
            [ left, right ]

        Expression.OperatorApplication "|>" _ left right ->
            [ left, right ]

        Expression.OperatorApplication _ _ left right ->
            [ left, right ]

        Expression.ListExpr elements ->
            elements

        Expression.IfBlock cond then_ else_ ->
            [ cond, then_, else_ ]

        Expression.ParenthesizedExpression expr ->
            [ expr ]

        Expression.LetExpression letBlock ->
            List.foldr
                (\(Node _ let_) list ->
                    case let_ of
                        Expression.LetFunction { declaration } ->
                            (Node.value declaration).expression :: list

                        Expression.LetDestructuring _ expr ->
                            expr :: list
                )
                [ letBlock.expression ]
                letBlock.declarations

        Expression.CaseExpression caseBlock ->
            caseBlock.expression :: List.map Tuple.second caseBlock.cases

        Expression.LambdaExpression lambda ->
            [ lambda.expression ]

        Expression.TupledExpression expressions ->
            expressions

        Expression.RecordExpr fields ->
            List.map (\(Node _ ( _, expr )) -> expr) fields

        Expression.RecordUpdateExpression _ setters ->
            List.map (\(Node _ ( _, expr )) -> expr) setters

        Expression.Negation expr ->
            [ expr ]

        Expression.RecordAccess expr _ ->
            [ expr ]

        _ ->
            []
