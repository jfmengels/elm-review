module Review.Project.ProjectModule exposing
    ( OpaqueProjectModule, create
    , path, source, ast, astArray
    , contentHash, moduleName, isInSourceDirectories, moduleId
    , setIsInSourceDirectories
    , ProjectModule, toRecord
    )

{-| Represents a parsed file.

@docs OpaqueProjectModule, create

@docs path, source, ast, astArray
@docs contentHash, moduleName, isInSourceDirectories, moduleId
@docs setIsInSourceDirectories

@docs ProjectModule, toRecord

-}

import Elm.Syntax.File
import Elm.Syntax.Module
import Elm.Syntax.ModuleName exposing (ModuleName)
import Elm.Syntax.Node as Node exposing (Node(..))
import Review.AstArray as AstArray exposing (AstArray)
import Review.Cache.ContentHash as ContentHash exposing (ContentHash)
import Review.FilePath exposing (FilePath)
import Review.Project.ModuleIds exposing (ModuleId)


type OpaqueProjectModule
    = OpaqueProjectModule ProjectModule


type alias ProjectModule =
    { path : String
    , source : String
    , ast : Elm.Syntax.File.File
    , astArray : AstArray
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
    OpaqueProjectModule
        { path = params.path
        , source = params.source
        , ast = sanitizeModule params.ast
        , astArray = AstArray.build params.ast.declarations
        , moduleName =
            params.ast.moduleDefinition
                |> Node.value
                |> Elm.Syntax.Module.moduleName
        , contentHash = ContentHash.hash params.source
        , isInSourceDirectories = params.isInSourceDirectories
        , moduleId = params.moduleId
        }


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
    module_.ast


astArray : OpaqueProjectModule -> AstArray
astArray (OpaqueProjectModule module_) =
    module_.astArray


moduleName : OpaqueProjectModule -> ModuleName
moduleName (OpaqueProjectModule module_) =
    module_.moduleName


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
    module_
