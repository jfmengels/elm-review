module Review.Project exposing
    ( Project, new
    , ProjectModule, addModule, addParsedModule, addLazilyParsedModule
    , removeModule
    , getModuleByPath, modules, modulesThatFailedToParse
    , addElmJson, elmJson
    , addReadme, readme
    , addExtraFiles, addExtraFile, updateFile
    , removeExtraFile, removeFile
    , extraFiles
    , addDependency
    , removeDependency, removeDependencies
    , directDependencies, dependencies
    , Diff(..), diffV2, diff
    , precomputeModuleGraph
    )

{-| Represents the contents of the project to be analyzed. This information will
then be fed to the review rules.

You may need to use use this module if you want

  - to create test cases where the project is in a certain configuration
  - to make `elm-review` run in a new environment

You can safely ignore this module if you just want to write a review rule that
does not look at project information (like the `elm.json`, dependencies, ...).

@docs Project, new


## Elm modules

@docs ProjectModule, addModule, addParsedModule, addLazilyParsedModule
@docs removeModule
@docs getModuleByPath, modules, modulesThatFailedToParse


# `elm.json`

@docs addElmJson, elmJson


# `README.md`

@docs addReadme, readme


# Extra files

"Extra files" are files that `elm-review` doesn't load by default because they do not relate to Elm source files or Elm packages,
that rules can then visit.

@docs addExtraFiles, addExtraFile, updateFile
@docs removeExtraFile, removeFile
@docs extraFiles


# Project dependencies

@docs addDependency
@docs removeDependency, removeDependencies
@docs directDependencies, dependencies


# Diffing

@docs Diff, diffV2, diff


## Deprecated

@docs precomputeModuleGraph

-}

import Dict exposing (Dict)
import Elm.Package
import Elm.Project
import Elm.Syntax.File
import Elm.Syntax.Module
import Elm.Syntax.ModuleName exposing (ModuleName)
import Elm.Syntax.Node as Node
import Path
import Review.Cache.ContentHash as ContentHash
import Review.FileParser as FileParser
import Review.FilePath exposing (FilePath)
import Review.Project.Dependency as Dependency exposing (Dependency)
import Review.Project.Internal as Internal exposing (Project, ProjectInternals)
import Review.Project.ModuleIds as ModuleIds exposing (ModuleId, ModuleIds)
import Review.Project.ProjectCache as ProjectCache
import Review.Project.ProjectModule as ProjectModule exposing (OpaqueProjectModule)
import Review.WorkList as WorkList
import Vendor.Graph as Graph



-- PROJECT


{-| Holds all the information related to the project such as the contents of
the `elm.json` file, the project modules and the project dependencies.
-}
type alias Project =
    Internal.Project


{-| Create a new empty Project.

**For tests**, you can also start of with a project that contains the `elm/core` dependency using
[`Review.Test.Dependencies.projectWithElmCore`](./Review-Test-Dependencies#projectWithElmCore). Some more prepared
dependencies can be found in that same module.

-}
new : Project
new =
    Internal.Project
        { modulesByPath = Dict.empty
        , modulesThatFailedToParse = Dict.empty
        , moduleIds = ModuleIds.empty
        , elmJson = Nothing
        , readme = Nothing
        , extraFiles = Dict.empty
        , extraFilesContentHash = Nothing
        , extraFilesContentHashes = Dict.empty
        , dependencies = Dict.empty
        , directDependencies = Dict.empty
        , moduleGraph = Graph.empty
        , sourceDirectories = [ "src/" ]
        , cache = ProjectCache.empty
        , sortedModules = Internal.NeedsToAddNewEdgesToGraph Dict.empty
        , workList = WorkList.empty
        }



-- PROJECT FILES


{-| Represents a parsed file.
-}
type alias ProjectModule =
    ProjectModule.ProjectModule


{-| Add an Elm file to the project. If a file with the same path already exists,
then it will replace it.

If the file is syntactically valid Elm code, it will then be analyzed by the
review rules. Otherwise, the file will be added to the list of files that failed
to parse, which you can get using [`modulesThatFailedToParse`](#modulesThatFailedToParse),
and for which a parsing error will be reported when running [`the review function`](./Review-Rule#reviewV3).

-}
addModule : { path : String, source : String } -> Project -> Project
addModule { path, source } ((Internal.Project p) as project) =
    case FileParser.parse source of
        Ok ast ->
            addParsedModule
                { path = path
                , source = source
                , ast = ast
                }
                project

        Err _ ->
            Internal.Project { p | modulesThatFailedToParse = Dict.insert (Path.makeOSAgnostic path) source p.modulesThatFailedToParse }


{-| Add an already parsed module to the project. This module will then be analyzed by the rules.
-}
addParsedModule : { path : String, source : String, ast : Elm.Syntax.File.File } -> Project -> Project
addParsedModule { path, source, ast } project =
    addModuleHelp
        path
        (ast.moduleDefinition
            |> Node.value
            |> Elm.Syntax.Module.moduleName
        )
        (\params ->
            ProjectModule.create
                { path = params.path
                , source = source
                , ast = ast
                , isInSourceDirectories = params.isInSourceDirectories
                , moduleId = params.moduleId
                }
        )
        project


{-| Add an already parsed module to the project, without keeping its AST in memory. This module will then be analyzed by the rules.

This is the same as [`addParsedModule`](#addParsedModule), except that the AST is only computed when `elm-review` needs it to
analyze the module, and gets forgotten afterwards. In large projects, the ASTs take a lot more memory than the rest,
so prefer this function if you can get the AST from a more compact form, such as a JSON string.

`ast` may be called several times, and needs to always return the AST for the given source code.
`moduleName` and `importedModules` need to be the ones found in that AST.

-}
addLazilyParsedModule :
    { path : String
    , source : String
    , moduleName : List String
    , importedModules : List (List String)
    , ast : () -> Elm.Syntax.File.File
    }
    -> Project
    -> Project
addLazilyParsedModule { path, source, moduleName, importedModules, ast } project =
    addModuleHelp
        path
        moduleName
        (\params ->
            ProjectModule.createLazy
                { path = params.path
                , source = source
                , getAst = ast
                , moduleName = moduleName
                , importedModules = importedModules
                , isInSourceDirectories = params.isInSourceDirectories
                , moduleId = params.moduleId
                }
        )
        project


addModuleHelp :
    String
    -> ModuleName
    -> ({ path : FilePath, isInSourceDirectories : Bool, moduleId : ModuleId } -> OpaqueProjectModule)
    -> Project
    -> Project
addModuleHelp path moduleName createModule (Internal.Project project) =
    let
        osAgnosticPath : FilePath
        osAgnosticPath =
            Path.makeOSAgnostic path

        ( moduleId, moduleIds ) =
            ModuleIds.addAndGet moduleName project.moduleIds

        module_ : OpaqueProjectModule
        module_ =
            createModule
                { path = osAgnosticPath
                , isInSourceDirectories = List.any (\dir -> String.startsWith dir osAgnosticPath) project.sourceDirectories
                , moduleId = moduleId
                }

        result : { moduleIds : ModuleIds, edgeChanges : Dict ModuleId (List Internal.EdgeChange) }
        result =
            Internal.addModuleToGraph
                module_
                (Dict.get osAgnosticPath project.modulesByPath)
                moduleIds
                (case project.sortedModules of
                    Internal.ComputedSortedModules _ ->
                        Dict.empty

                    Internal.NeedsToAddNewEdgesToGraph edgeChanges ->
                        edgeChanges
                )
    in
    Internal.Project
        { project
            | moduleGraph = Graph.addNode (Graph.Node moduleId (ProjectModule.path module_)) project.moduleGraph
            , moduleIds = result.moduleIds
            , modulesByPath = Dict.insert osAgnosticPath module_ project.modulesByPath
            , modulesThatFailedToParse = Dict.remove osAgnosticPath project.modulesThatFailedToParse
            , sortedModules =
                if Dict.isEmpty result.edgeChanges then
                    project.sortedModules

                else
                    Internal.NeedsToAddNewEdgesToGraph result.edgeChanges
            , workList = WorkList.touchedModule path project.workList
        }


{-| Remove a module from the project by its path.
-}
removeModule : String -> Project -> Project
removeModule path (Internal.Project project) =
    case Dict.get path project.modulesByPath of
        Just module_ ->
            let
                moduleId : ModuleId
                moduleId =
                    ProjectModule.moduleId module_

                edgeChanges : Dict ModuleId (List Internal.EdgeChange)
                edgeChanges =
                    Internal.removeModuleFromGraph
                        moduleId
                        project.moduleGraph
                        (case project.sortedModules of
                            Internal.ComputedSortedModules _ ->
                                Dict.empty

                            Internal.NeedsToAddNewEdgesToGraph edgeChanges_ ->
                                edgeChanges_
                        )
            in
            Internal.Project
                { project
                    | modulesByPath = Dict.remove path project.modulesByPath
                    , moduleGraph = Graph.removeNode moduleId project.moduleGraph
                    , modulesThatFailedToParse = Dict.remove path project.modulesThatFailedToParse
                    , sortedModules =
                        if Dict.isEmpty edgeChanges then
                            project.sortedModules

                        else
                            Internal.NeedsToAddNewEdgesToGraph edgeChanges
                }

        Nothing ->
            Internal.Project
                { project
                    | modulesThatFailedToParse = Dict.remove path project.modulesThatFailedToParse
                }


{-| Get a module by its path.
-}
getModuleByPath : String -> Project -> Maybe ProjectModule
getModuleByPath path (Internal.Project project) =
    Dict.get path project.modulesByPath
        |> Maybe.map ProjectModule.toRecord


{-| Get the list of modules in the project.
-}
modules : Project -> List ProjectModule
modules (Internal.Project project) =
    Dict.foldr
        (\_ mod acc -> ProjectModule.toRecord mod :: acc)
        []
        project.modulesByPath


{-| Get the list of file paths that failed to parse because they were syntactically invalid Elm code.
-}
modulesThatFailedToParse : Project -> List { path : String, source : String }
modulesThatFailedToParse (Internal.Project project) =
    Dict.toList project.modulesThatFailedToParse
        |> List.map (\( path, source ) -> { path = path, source = source })


{-| Precomputes the module graph.

**@deprecated** This is not useful anymore.

-}
precomputeModuleGraph : Project -> Project
precomputeModuleGraph =
    identity



-- `elm.json`


{-| Add the content of the `elm.json` file to the project, making it
available for rules to access using
[`Review.Rule.withElmJsonModuleVisitor`](./Review-Rule#withElmJsonModuleVisitor) and
[`Review.Rule.withElmJsonProjectVisitor`](./Review-Rule#withElmJsonProjectVisitor).

The `raw` value should be the raw JSON as a string, and `project` corresponds to
[`elm/project-metadata-utils`'s `Elm.Project.Project` type](https://package.elm-lang.org/packages/elm/project-metadata-utils/latest/Elm-Project#Project).

-}
addElmJson : { path : String, raw : String, project : Elm.Project.Project } -> Project -> Project
addElmJson elmJson_ (Internal.Project project) =
    let
        sourceDirectories : List String
        sourceDirectories =
            Internal.sourceDirectoriesForProject elmJson_.project

        modules_ : Dict String ProjectModule.OpaqueProjectModule
        modules_ =
            if project.sourceDirectories == sourceDirectories then
                project.modulesByPath

            else
                Dict.map
                    (\path module_ ->
                        ProjectModule.setIsInSourceDirectories
                            (List.any (\dir -> String.startsWith dir path) sourceDirectories)
                            module_
                    )
                    project.modulesByPath
    in
    Internal.Project
        { project
            | elmJson = Just ( elmJson_, ContentHash.hash elmJson_.raw )
            , sourceDirectories = sourceDirectories
            , modulesByPath = modules_
            , directDependencies = computeDirectDependencies elmJson_.project project.dependencies
            , workList = WorkList.touchedElmJson project.workList
        }


computeDirectDependencies : Elm.Project.Project -> Dict String Dependency -> Dict String Dependency
computeDirectDependencies elmJsonProject dependencies_ =
    case elmJsonProject of
        Elm.Project.Application { depsDirect, testDepsDirect } ->
            let
                allDeps : List String
                allDeps =
                    List.map (\( name, _ ) -> Elm.Package.toString name) (depsDirect ++ testDepsDirect)
            in
            Dict.filter (\depName _ -> List.member depName allDeps) dependencies_

        Elm.Project.Package { deps, testDeps } ->
            let
                allDeps : List String
                allDeps =
                    List.map (\( name, _ ) -> Elm.Package.toString name) (deps ++ testDeps)
            in
            Dict.filter (\depName _ -> List.member depName allDeps) dependencies_


{-| Get the contents of the `elm.json` file, if available.

This will give you a `Elm.Project.Project` type from the
[`elm/project-metadata-utils`](https://package.elm-lang.org/packages/elm/project-metadata-utils/1.0.0/Elm-Project)
package, so you will need to install and use it to gain access to the
information from the `elm.json` file.

-}
elmJson : Project -> Maybe { path : String, raw : String, project : Elm.Project.Project }
elmJson (Internal.Project project) =
    Maybe.map Tuple.first project.elmJson



-- `README.md`


{-| Add the content of the `README.md` file to the project, making it
available for rules to access using
[`Review.Rule.withReadmeModuleVisitor`](./Review-Rule#withReadmeModuleVisitor) and
[`Review.Rule.withReadmeProjectVisitor`](./Review-Rule#withReadmeProjectVisitor).
-}
addReadme : { path : String, content : String } -> Project -> Project
addReadme readme_ (Internal.Project project) =
    Internal.Project
        { project
            | readme = Just ( readme_, ContentHash.hash readme_.content )
            , workList = WorkList.touchedReadme project.workList
        }


{-| Get the contents of the `README.md` file, if available.
-}
readme : Project -> Maybe { path : String, content : String }
readme (Internal.Project project) =
    Maybe.map Tuple.first project.readme


{-| Add (or update) extra files to the project.
-}
addExtraFiles : Dict String String -> Project -> Project
addExtraFiles newFiles (Internal.Project project) =
    let
        ( updatedExtraFiles, extraFilesContentHashes ) =
            Dict.foldl
                (\path content ( extraFiles_, hashes ) ->
                    ( Dict.insert path content extraFiles_
                    , Dict.insert path (ContentHash.hash content) hashes
                    )
                )
                ( project.extraFiles, project.extraFilesContentHashes )
                newFiles
    in
    Internal.Project
        { project
            | extraFiles = updatedExtraFiles
            , extraFilesContentHashes = extraFilesContentHashes
            , workList = WorkList.touchedExtraFiles project.workList
        }


{-| Add (or update) a single extra file to the project.
-}
addExtraFile : { path : String, source : String } -> Project -> Project
addExtraFile file (Internal.Project project) =
    Internal.Project
        { project
            | extraFiles = Dict.insert file.path file.source project.extraFiles
            , extraFilesContentHashes = Dict.insert file.path (ContentHash.hash file.source) project.extraFilesContentHashes
            , workList = WorkList.touchedExtraFiles project.workList
        }


{-| Get the extra files in the project.
-}
extraFiles : Project -> Dict String String
extraFiles (Internal.Project project) =
    project.extraFiles


{-| Update an existing file in the project. The file can be an Elm file of the project
and/or an extra file.
-}
updateFile : { path : String, source : String } -> Project -> Project
updateFile file ((Internal.Project project) as rawProject) =
    let
        withElmModule : Project
        withElmModule =
            if Dict.member file.path project.modulesByPath then
                addModule file rawProject

            else
                rawProject
    in
    if Dict.member file.path project.extraFilesContentHashes then
        addExtraFile file withElmModule

    else
        withElmModule


{-| Remove a single extra file from the project.
-}
removeExtraFile : String -> Project -> Project
removeExtraFile filePath (Internal.Project project) =
    Internal.Project
        { project
            | extraFiles = Dict.remove filePath project.extraFiles
            , extraFilesContentHashes = Dict.remove filePath project.extraFilesContentHashes
            , workList = WorkList.touchedExtraFiles project.workList
        }


{-| Remove an existing file from the project. The file can be an Elm file of the project
and/or an extra file.
-}
removeFile : String -> Project -> Project
removeFile filePath ((Internal.Project project) as rawProject) =
    let
        withoutElmModule : Project
        withoutElmModule =
            if Dict.member filePath project.modulesByPath then
                removeModule filePath rawProject

            else
                rawProject
    in
    if Dict.member filePath project.extraFilesContentHashes then
        removeExtraFile filePath withoutElmModule

    else
        withoutElmModule


{-| Add a dependency to the project. These will be available for rules to make
better assumptions on what is happening in the code.

Knowing the dependencies of the project will also help better parse the source
files, since the dependencies will allow us to know the precedence and
associativity of operators, which has an impact on the resulting AST when
parsing a file.

**For tests**, `elm-review` comes with a few dependencies that you can find in
[`Review.Test.Dependencies`](./Review-Test-Dependencies).

-}
addDependency : Dependency -> Project -> Project
addDependency dependency (Internal.Project project) =
    let
        dependencyName : String
        dependencyName =
            Dependency.name dependency
    in
    Internal.Project
        { project
            | dependencies =
                Dict.insert
                    dependencyName
                    dependency
                    project.dependencies
            , directDependencies =
                if isDirectDependency (Maybe.map (Tuple.first >> .project) project.elmJson) dependencyName then
                    Dict.insert
                        dependencyName
                        dependency
                        project.directDependencies

                else
                    project.directDependencies
            , workList = WorkList.touchedElmJson project.workList
        }


isDirectDependency : Maybe Elm.Project.Project -> String -> Bool
isDirectDependency elmJsonProject dependencyName =
    case elmJsonProject of
        Just (Elm.Project.Application { depsDirect, testDepsDirect }) ->
            List.any (\( name, _ ) -> Elm.Package.toString name == dependencyName) depsDirect
                || List.any (\( name, _ ) -> Elm.Package.toString name == dependencyName) testDepsDirect

        Just (Elm.Project.Package { deps, testDeps }) ->
            List.any (\( name, _ ) -> Elm.Package.toString name == dependencyName) deps
                || List.any (\( name, _ ) -> Elm.Package.toString name == dependencyName) testDeps

        Nothing ->
            True


{-| Remove a dependency from a project by name.
-}
removeDependency : String -> Project -> Project
removeDependency dependencyName (Internal.Project project) =
    Internal.Project
        { project
            | dependencies = Dict.remove dependencyName project.dependencies
            , directDependencies = Dict.remove dependencyName project.directDependencies
            , workList = WorkList.touchedElmJson project.workList
        }


{-| Remove all dependencies of a project. Use this to flush the dependencies of
a project when they are changed, before re-adding them.
-}
removeDependencies : Project -> Project
removeDependencies (Internal.Project project) =
    Internal.Project
        { project
            | dependencies = Dict.empty
            , workList = WorkList.touchedElmJson project.workList
        }


{-| Get the [dependencies](./Review-Project-Dependency#Dependency) of the project.
-}
dependencies : Project -> Dict String Dependency
dependencies (Internal.Project project) =
    project.dependencies


{-| Get the direct [dependencies](./Review-Project-Dependency#Dependency) of the project.
-}
directDependencies : Project -> Dict String Dependency
directDependencies (Internal.Project project) =
    case Maybe.map (\( elmJson_, _ ) -> elmJson_.project) project.elmJson of
        Just (Elm.Project.Application { depsDirect, testDepsDirect }) ->
            let
                allDeps : List String
                allDeps =
                    List.map (\( name, _ ) -> Elm.Package.toString name) (depsDirect ++ testDepsDirect)
            in
            Dict.filter (\depName _ -> List.member depName allDeps) project.dependencies

        Just (Elm.Project.Package { deps, testDeps }) ->
            let
                allDeps : List String
                allDeps =
                    List.map (\( name, _ ) -> Elm.Package.toString name) (deps ++ testDeps)
            in
            Dict.filter (\depName _ -> List.member depName allDeps) project.dependencies

        Nothing ->
            project.dependencies


unwrap : Project -> ProjectInternals
unwrap (Internal.Project project) =
    project


{-| Get the files that have been modified between two versions of a Project.

Added or removed files are ignored.

-}
diff : { before : Project, after : Project } -> List { path : String, before : String, after : String }
diff projects =
    let
        projects_ : { before : ProjectInternals, after : ProjectInternals }
        projects_ =
            { before = unwrap projects.before, after = unwrap projects.after }
    in
    []
        |> diffElmJson projects_
        |> diffReadme projects_
        |> diffExtraFiles projects_
        |> diffElmFiles projects_


{-| Get the files that have been modified between two versions of a Project.

Includes removed files but added files are ignored.

-}
diffV2 : { before : Project, after : Project } -> List { path : String, diff : Diff }
diffV2 projects =
    let
        projects_ : { before : ProjectInternals, after : ProjectInternals }
        projects_ =
            { before = unwrap projects.before, after = unwrap projects.after }
    in
    []
        |> diffElmJson2 projects_
        |> diffReadme2 projects_
        |> diffExtraFiles2 projects_
        |> diffElmFiles2 projects_


{-| The kind of change associated to a file. A file was either edited or removed.
-}
type Diff
    = Edited { before : String, after : String }
    | Removed


diffElmJson : { before : ProjectInternals, after : ProjectInternals } -> List { path : String, before : String, after : String } -> List { path : String, before : String, after : String }
diffElmJson { before, after } list =
    case before.elmJson of
        Nothing ->
            list

        Just ( elmJsonBefore, beforeHash ) ->
            case after.elmJson of
                Nothing ->
                    list

                Just ( elmJsonAfter, afterHash ) ->
                    if beforeHash == afterHash then
                        list

                    else
                        { path = elmJsonAfter.path, before = elmJsonBefore.raw, after = elmJsonAfter.raw } :: list


diffElmJson2 : { before : ProjectInternals, after : ProjectInternals } -> List { path : String, diff : Diff } -> List { path : String, diff : Diff }
diffElmJson2 { before, after } list =
    case before.elmJson of
        Nothing ->
            list

        Just ( elmJsonBefore, beforeHash ) ->
            case after.elmJson of
                Nothing ->
                    list

                Just ( elmJsonAfter, afterHash ) ->
                    if beforeHash == afterHash then
                        list

                    else
                        { path = elmJsonAfter.path, diff = Edited { before = elmJsonBefore.raw, after = elmJsonAfter.raw } } :: list


diffReadme : { before : ProjectInternals, after : ProjectInternals } -> List { path : String, before : String, after : String } -> List { path : String, before : String, after : String }
diffReadme { before, after } list =
    case before.readme of
        Nothing ->
            list

        Just ( readmeBefore, beforeHash ) ->
            case after.readme of
                Nothing ->
                    list

                Just ( readmeAfter, afterHash ) ->
                    if beforeHash == afterHash then
                        list

                    else
                        { path = readmeAfter.path, before = readmeBefore.content, after = readmeAfter.content } :: list


diffReadme2 : { before : ProjectInternals, after : ProjectInternals } -> List { path : String, diff : Diff } -> List { path : String, diff : Diff }
diffReadme2 { before, after } list =
    case before.readme of
        Nothing ->
            list

        Just ( readmeBefore, beforeHash ) ->
            case after.readme of
                Nothing ->
                    list

                Just ( readmeAfter, afterHash ) ->
                    if beforeHash == afterHash then
                        list

                    else
                        { path = readmeAfter.path, diff = Edited { before = readmeBefore.content, after = readmeAfter.content } } :: list


diffExtraFiles : { before : ProjectInternals, after : ProjectInternals } -> List { path : String, before : String, after : String } -> List { path : String, before : String, after : String }
diffExtraFiles { before, after } list =
    if before.extraFilesContentHashes == after.extraFilesContentHashes then
        list

    else
        Dict.merge
            (\_ _ acc -> acc)
            (\path beforeHash afterHash acc ->
                if beforeHash /= afterHash then
                    case Maybe.map2 Tuple.pair (Dict.get path before.extraFiles) (Dict.get path after.extraFiles) of
                        Nothing ->
                            acc

                        Just ( beforeSource, afterSource ) ->
                            { path = path, before = beforeSource, after = afterSource } :: acc

                else
                    acc
            )
            (\_ _ acc -> acc)
            before.extraFilesContentHashes
            after.extraFilesContentHashes
            list


diffExtraFiles2 : { before : ProjectInternals, after : ProjectInternals } -> List { path : String, diff : Diff } -> List { path : String, diff : Diff }
diffExtraFiles2 { before, after } list =
    if before.extraFilesContentHashes == after.extraFilesContentHashes then
        list

    else
        Dict.merge
            (\path _ acc ->
                { path = path, diff = Removed } :: acc
            )
            (\path beforeHash afterHash acc ->
                if beforeHash /= afterHash then
                    case Maybe.map2 Tuple.pair (Dict.get path before.extraFiles) (Dict.get path after.extraFiles) of
                        Nothing ->
                            acc

                        Just ( beforeSource, afterSource ) ->
                            { path = path, diff = Edited { before = beforeSource, after = afterSource } } :: acc

                else
                    acc
            )
            (\_ _ acc -> acc)
            before.extraFilesContentHashes
            after.extraFilesContentHashes
            list


diffElmFiles : { before : ProjectInternals, after : ProjectInternals } -> List { path : String, before : String, after : String } -> List { path : String, before : String, after : String }
diffElmFiles { before, after } list =
    Dict.merge
        (\_ _ acc -> acc)
        (\path beforeModule afterModule acc ->
            if ProjectModule.contentHash beforeModule /= ProjectModule.contentHash afterModule then
                { path = path, before = ProjectModule.source beforeModule, after = ProjectModule.source afterModule } :: acc

            else
                acc
        )
        (\_ _ acc -> acc)
        before.modulesByPath
        after.modulesByPath
        list


diffElmFiles2 : { before : ProjectInternals, after : ProjectInternals } -> List { path : String, diff : Diff } -> List { path : String, diff : Diff }
diffElmFiles2 { before, after } list =
    Dict.merge
        (\path _ acc ->
            { path = path, diff = Removed } :: acc
        )
        (\path beforeModule afterModule acc ->
            if ProjectModule.contentHash beforeModule /= ProjectModule.contentHash afterModule then
                { path = path
                , diff = Edited { before = ProjectModule.source beforeModule, after = ProjectModule.source afterModule }
                }
                    :: acc

            else
                acc
        )
        (\_ _ acc -> acc)
        before.modulesByPath
        after.modulesByPath
        list
