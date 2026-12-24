module Review.Project.ProjectModule exposing
    ( OpaqueProjectModule, create, createLazy, load
    , path, source, ast, contentHash, moduleName, importedModules, isInSourceDirectories, moduleId
    , setIsInSourceDirectories
    , ProjectModule, toRecord
    )

{-| Represents a parsed file.

@docs OpaqueProjectModule, create, createLazy, load

@docs path, source, ast, contentHash, moduleName, importedModules, isInSourceDirectories, moduleId
@docs setIsInSourceDirectories

@docs ProjectModule, toRecord

-}

import Elm.Syntax.File
import Elm.Syntax.Module
import Elm.Syntax.ModuleName exposing (ModuleName)
import Elm.Syntax.Node as Node exposing (Node(..))
import Review.Cache.ContentHash as ContentHash exposing (ContentHash)
import Review.FilePath exposing (FilePath)
import Review.Project.ModuleIds exposing (ModuleId)


type OpaqueProjectModule
    = OpaqueProjectModule
        { path : String
        , source : String
        , getAst : () -> Elm.Syntax.File.File
        , moduleName : ModuleName
        , importedModules : List ModuleName
        , contentHash : ContentHash
        , isInSourceDirectories : Bool
        , moduleId : ModuleId
        }


type alias ProjectModule =
    { path : String
    , source : String
    , ast : Elm.Syntax.File.File
    , moduleName : ModuleName
    , contentHash : ContentHash
    , isInSourceDirectories : Bool
    , moduleId : ModuleId
    }


create :
    { path : String
    , source : String
    , ast : Elm.Syntax.File.File
    , isInSourceDirectories : Bool
    , moduleId : ModuleId
    }
    -> OpaqueProjectModule
create params =
    let
        ast_ : Elm.Syntax.File.File
        ast_ =
            sanitizeModule params.ast
    in
    OpaqueProjectModule
        { path = params.path
        , source = params.source
        , getAst = \() -> ast_
        , moduleName =
            params.ast.moduleDefinition
                |> Node.value
                |> Elm.Syntax.Module.moduleName
        , importedModules = List.map (\(Node _ import_) -> Node.value import_.moduleName) params.ast.imports
        , contentHash = ContentHash.hash params.source
        , isInSourceDirectories = params.isInSourceDirectories
        , moduleId = params.moduleId
        }


{-| Create a module whose AST will be computed every time it is needed, instead of being kept in memory.
-}
createLazy :
    { path : String
    , source : String
    , getAst : () -> Elm.Syntax.File.File
    , moduleName : ModuleName
    , importedModules : List ModuleName
    , isInSourceDirectories : Bool
    , moduleId : ModuleId
    }
    -> OpaqueProjectModule
createLazy params =
    OpaqueProjectModule
        { path = params.path
        , source = params.source
        , getAst = \() -> sanitizeModule (params.getAst ())
        , moduleName = params.moduleName
        , importedModules = params.importedModules
        , contentHash = ContentHash.hash params.source
        , isInSourceDirectories = params.isInSourceDirectories
        , moduleId = params.moduleId
        }


{-| Compute the AST once, so that using it several times is free. The result should not be stored in the project,
as that would keep the AST in memory.
-}
load : OpaqueProjectModule -> OpaqueProjectModule
load (OpaqueProjectModule module_) =
    let
        ast_ : Elm.Syntax.File.File
        ast_ =
            module_.getAst ()
    in
    OpaqueProjectModule { module_ | getAst = \() -> ast_ }


sanitizeModule : Elm.Syntax.File.File -> Elm.Syntax.File.File
sanitizeModule ast_ =
    { ast_ | comments = List.sortBy (\(Node range _) -> positionAsInt range.start) ast_.comments }


positionAsInt : { row : Int, column : Int } -> Int
positionAsInt { row, column } =
    -- This is a quick and simple heuristic to be able to sort ranges.
    -- It is entirely based on the assumption that no line is longer than
    -- 1.000.000 characters long, which the compiler does not support for Elm 0.19.1.
    row * 1000000 + column


path : OpaqueProjectModule -> FilePath
path (OpaqueProjectModule module_) =
    module_.path


source : OpaqueProjectModule -> String
source (OpaqueProjectModule module_) =
    module_.source


ast : OpaqueProjectModule -> Elm.Syntax.File.File
ast (OpaqueProjectModule module_) =
    module_.getAst ()


moduleName : OpaqueProjectModule -> ModuleName
moduleName (OpaqueProjectModule module_) =
    module_.moduleName


importedModules : OpaqueProjectModule -> List ModuleName
importedModules (OpaqueProjectModule module_) =
    module_.importedModules


contentHash : OpaqueProjectModule -> ContentHash
contentHash (OpaqueProjectModule module_) =
    module_.contentHash


isInSourceDirectories : OpaqueProjectModule -> Bool
isInSourceDirectories (OpaqueProjectModule module_) =
    module_.isInSourceDirectories


moduleId : OpaqueProjectModule -> ModuleId
moduleId (OpaqueProjectModule module_) =
    module_.moduleId


setIsInSourceDirectories : Bool -> OpaqueProjectModule -> OpaqueProjectModule
setIsInSourceDirectories isInSourceDirectories_ (OpaqueProjectModule module_) =
    OpaqueProjectModule { module_ | isInSourceDirectories = isInSourceDirectories_ }


toRecord : OpaqueProjectModule -> ProjectModule
toRecord (OpaqueProjectModule module_) =
    { path = module_.path
    , source = module_.source
    , ast = module_.getAst ()
    , moduleName = module_.moduleName
    , contentHash = module_.contentHash
    , isInSourceDirectories = module_.isInSourceDirectories
    , moduleId = module_.moduleId
    }
