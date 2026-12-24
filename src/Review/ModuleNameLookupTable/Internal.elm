module Review.ModuleNameLookupTable.Internal exposing (ModuleNameLookupTable(..), empty, fromList, toRangeLike)

import Dict exposing (Dict)
import Elm.Syntax.ModuleName exposing (ModuleName)
import Elm.Syntax.Range exposing (Range)


type ModuleNameLookupTable
    = ModuleNameLookupTable ModuleName (Dict RangeLike ModuleName)


empty : ModuleName -> ModuleNameLookupTable
empty currentModuleName =
    ModuleNameLookupTable currentModuleName Dict.empty


fromList : ModuleName -> List ( Range, ModuleName ) -> ModuleNameLookupTable
fromList fileModuleName list =
    List.foldl
        (\( range, moduleName ) dict ->
            Dict.insert (toRangeLike range) moduleName dict
        )
        Dict.empty
        list
        |> ModuleNameLookupTable fileModuleName


type alias RangeLike =
    ( Int, Int )


toRangeLike : Range -> RangeLike
toRangeLike { start, end } =
    -- TODO Optimization with elm-syntax v8
    -- They We could only look the at the start because it is not possible for 2 nodes to have the same position.
    --
    --   type alias RangeLike =
    --       Int
    --
    --   toRangeLike { start } =
    --       start.row * 65536 + start.column
    --
    -- Unfortunately with v7 this is not possible, because we do not have the position of the
    -- operator with `Expression.OperatorApplication`, creating a collision when looking for the
    -- module name for `+` in `a + b`, as that conflicts with the position for `a`.
    --
    -- Note: This multiplies instead of using `Bitwise.shiftLeftBy 16`, because bitwise operations work on 32 bits, meaning
    -- that positions 65536 lines apart would be considered to be the same.
    ( start.row * 65536 + start.column
    , end.row * 65536 + end.column
    )
