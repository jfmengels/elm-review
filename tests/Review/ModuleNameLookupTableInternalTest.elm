module Review.ModuleNameLookupTableInternalTest exposing (all)

import Elm.Syntax.Range exposing (Range)
import Expect
import Review.ModuleNameLookupTable as ModuleNameLookupTable
import Review.ModuleNameLookupTable.Internal as Internal
import Test exposing (Test, describe, test)


all : Test
all =
    describe "Review.ModuleNameLookupTable.Internal"
        [ test "should not mix up positions that are 65536 lines apart" <|
            \() ->
                let
                    lookupTable : ModuleNameLookupTable.ModuleNameLookupTable
                    lookupTable =
                        Internal.fromList [ "A" ]
                            [ ( rangeAtRow 10, [ "First" ] )
                            , ( rangeAtRow (10 + 65536), [ "Second" ] )
                            , ( rangeAtRow (10 + 2 * 65536), [] )
                            ]
                in
                [ 10, 10 + 65536, 10 + 2 * 65536, 10 + 3 * 65536 ]
                    |> List.map (\row -> ModuleNameLookupTable.moduleNameAt lookupTable (rangeAtRow row))
                    |> Expect.equal [ Just [ "First" ], Just [ "Second" ], Just [], Nothing ]
        ]


rangeAtRow : Int -> Range
rangeAtRow row =
    { start = { row = row, column = 5 }, end = { row = row, column = 8 } }
