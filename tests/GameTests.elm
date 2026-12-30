{-
   This file is part of Elm Minesweeper.

   Elm Minesweeper is free software: you can redistribute it and/or modify it under
   the terms of the GNU Affero General Public License as published by the Free Software
   Foundation, either version 3 of the License, or (at your option) any later version.

   Elm Minesweeper is distributed in the hope that it will be useful, but WITHOUT ANY
   WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS FOR A
   PARTICULAR PURPOSE. See the GNU Affero General Public License for more details.

   You should have received a copy of the GNU Affero General Public License along with
   Elm Minesweeper. If not, see <https://www.gnu.org/licenses/>.

-}


module GameTests exposing (..)

import Element exposing (Device, DeviceClass(..), Orientation(..))
import Expect
import Fuzz exposing (intRange)
import Game.Game as Game
import Game.Internal as GameInternal
import Grid
import Json.Decode as Decode
import Random
import Set exposing (Set)
import Test exposing (..)
import Time
import Types exposing (..)


all : Test
all =
    describe "Check generation of a playgrid is reasonable"
        [ test "the list of all possible indizes is correct at index 0 0" <|
            \_ ->
                let
                    coords =
                        { x = 0, y = 0 }

                    width =
                        16

                    height =
                        30

                    openingArea =
                        calculateSurroundingAreaFields coords width height

                    filteredAllowedIndizes =
                        List.range 0 (width * height - 1)
                            |> List.filter (\i -> not (Set.member i openingArea))
                in
                GameInternal.generateListOfPossibleIndices (Grid.repeat width height InitGameCell) coords
                    |> Expect.equal filteredAllowedIndizes
        , fuzz2
            (intRange 0 15)
            (intRange 0 29)
            "the list of all possible indizes in a 16 x 30 grid for fuzzed coordinates click must be correct"
          <|
            \x y ->
                let
                    coords =
                        { x = x, y = y }

                    width =
                        16

                    height =
                        30

                    openingArea =
                        calculateSurroundingAreaFields coords width height

                    filteredAllowedIndizes =
                        List.range 0 (width * height - 1)
                            |> List.filter (\i -> not (Set.member i openingArea))
                in
                GameInternal.generateListOfPossibleIndices (Grid.repeat width height InitGameCell) coords
                    |> Expect.equal filteredAllowedIndizes
        ]


calculateSurroundingAreaFields : Coordinate -> Int -> Int -> Set Int
calculateSurroundingAreaFields coords width height =
    List.range (max 0 (coords.x - 1)) (min (width - 1) (coords.x + 1))
        |> List.concatMap (\x -> List.map (\y -> y * width + x) <| List.range (max 0 (coords.y - 1)) (min (height - 1) (coords.y + 1)))
        |> Set.fromList


decoderTests : Test
decoderTests =
    describe "Test the decoding of finished game history"
        [ test "Empty list should work" <|
            \_ -> Game.decodeStoredFinishedGameHistory "[]" |> Expect.equal []
        , test "Bulshit data should just return an empty list" <|
            \_ -> Game.decodeStoredFinishedGameHistory "asdf" |> Expect.equal []
        , test "Upgrade from version 0 to current version should work" <|
            \_ ->
                case Tuple.second extendedGridValue of
                    Nothing ->
                        Expect.fail "Testdata seems to be invalid"

                    Just x ->
                        Game.decodeStoredFinishedGameHistory (Tuple.first extendedGridValue) |> Expect.equal x
        , test "Version 1 round-trips multiple Won and Lost entries with all CellType and CellStatus combinations" <|
            \_ ->
                let
                    gridWon =
                        Grid.fromList
                            [ [ GameCell EmptyCell Opened, GameCell EmptyCell Untouched, GameCell EmptyCell Flagged ]
                            , [ GameCell (MineNeighbourCell 1) Opened, GameCell (MineNeighbourCell 2) Untouched, GameCell (MineNeighbourCell 3) Flagged ]
                            , [ GameCell MineCell Opened, GameCell MineCell Untouched, GameCell MineCell Flagged ]
                            ]

                    gridLost =
                        Grid.fromList
                            [ [ GameCell MineCell Opened, GameCell (MineNeighbourCell 8) Opened ]
                            , [ GameCell EmptyCell Flagged, GameCell MineCell Flagged ]
                            ]
                in
                case ( gridWon, gridLost ) of
                    ( Just g1, Just g2 ) ->
                        let
                            entries =
                                [ FinishedGameHistoryEntry g1 Won 12345 (Time.millisToPosix 1700000000000)
                                , FinishedGameHistoryEntry g2 Lost 6789 (Time.millisToPosix 1700000005000)
                                ]
                        in
                        GameInternal.encodeFinishedGameHistory entries
                            |> Game.decodeStoredFinishedGameHistory
                            |> Expect.equal entries

                    _ ->
                        Expect.fail "Testdata seems to be invalid"
        , test "Decodes legacy 'mine' alias and handles case-insensitive result and cellStatus" <|
            \_ ->
                let
                    json =
                        """
                        {
                            "version": 1,
                            "entries": [
                                {
                                    "grid": [
                                        [
                                            {"cellType":"mine","minesOnNeighbourCell":null,"cellStatus":"OPENED"},
                                            {"cellType":"emptyCell","minesOnNeighbourCell":null,"cellStatus":"Flagged"},
                                            {"cellType":"mineNeighbourCell","minesOnNeighbourCell":1,"cellStatus":"UNTOUCHED"}
                                        ]
                                    ],
                                    "result": "WON",
                                    "duration": 500,
                                    "posix": 42
                                },
                                {
                                    "grid": [
                                        [
                                            {"cellType":"mineCell","minesOnNeighbourCell":null,"cellStatus":"untouched"}
                                        ]
                                    ],
                                    "result": "Lost",
                                    "duration": 900,
                                    "posix": 99
                                }
                            ]
                        }
                        """

                    expected =
                        Maybe.map2
                            (\g1 g2 ->
                                [ FinishedGameHistoryEntry g1 Won 500 (Time.millisToPosix 42)
                                , FinishedGameHistoryEntry g2 Lost 900 (Time.millisToPosix 99)
                                ]
                            )
                            (Grid.fromList
                                [ [ GameCell MineCell Opened, GameCell EmptyCell Flagged, GameCell (MineNeighbourCell 1) Untouched ] ]
                            )
                            (Grid.fromList
                                [ [ GameCell MineCell Untouched ] ]
                            )
                in
                case expected of
                    Just entries ->
                        Game.decodeStoredFinishedGameHistory json
                            |> Expect.equal entries

                    Nothing ->
                        Expect.fail "Testdata seems to be invalid"
        , test "Rejects version 2 history" <|
            \_ ->
                let
                    json =
                        """{"version":2,"entries":[]}"""
                in
                Expect.all
                    [ \_ -> Decode.decodeString GameInternal.decodeFinishedGameHistory json |> Expect.err
                    , \_ -> Game.decodeStoredFinishedGameHistory json |> Expect.equal []
                    ]
                    ()
        , test "Rejects mineNeighbourCell with null minesOnNeighbourCell" <|
            \_ ->
                let
                    json =
                        """
                        {
                            "version": 1,
                            "entries": [
                                {
                                    "grid": [
                                        [ {"cellType":"mineNeighbourCell","minesOnNeighbourCell":null,"cellStatus":"opened"} ]
                                    ],
                                    "result": "won",
                                    "duration": 100,
                                    "posix": 1
                                }
                            ]
                        }
                        """
                in
                Expect.all
                    [ \_ -> Decode.decodeString GameInternal.decodeFinishedGameHistory json |> Expect.err
                    , \_ -> Game.decodeStoredFinishedGameHistory json |> Expect.equal []
                    ]
                    ()
        , test "Rejects ragged grid where rows have different lengths" <|
            \_ ->
                let
                    json =
                        """
                        {
                            "version": 1,
                            "entries": [
                                {
                                    "grid": [
                                        [ {"cellType":"emptyCell","minesOnNeighbourCell":null,"cellStatus":"opened"} ],
                                        [ {"cellType":"emptyCell","minesOnNeighbourCell":null,"cellStatus":"opened"}
                                        , {"cellType":"emptyCell","minesOnNeighbourCell":null,"cellStatus":"opened"}
                                        ]
                                    ],
                                    "result": "won",
                                    "duration": 100,
                                    "posix": 1
                                }
                            ]
                        }
                        """
                in
                Expect.all
                    [ \_ -> Decode.decodeString GameInternal.decodeFinishedGameHistory json |> Expect.err
                    , \_ -> Game.decodeStoredFinishedGameHistory json |> Expect.equal []
                    ]
                    ()
        ]


extendedGridValue : ( String, Maybe (List FinishedGameHistoryEntry) )
extendedGridValue =
    ( """
    [
        { "grid":
            [ [ {"cellType":"mineNeighbourCell","minesOnNeighbourCell":1,"cellStatus":"opened"}
              , {"cellType":"mineNeighbourCell","minesOnNeighbourCell":1,"cellStatus":"flagged"}
              ]
            , [ {"cellType":"mineNeighbourCell","minesOnNeighbourCell":1,"cellStatus":"untouched"}
              , {"cellType":"mineCell","minesOnNeighbourCell":null,"cellStatus":"opened"}
              ]
            ]
        , "result":"lost"
        , "time":1000
        }
    ]
"""
        |> String.replace "\t" ""
        |> String.replace "\n" ""
        |> String.replace " " ""
    , Maybe.map (\grid -> [ FinishedGameHistoryEntry grid Lost 1000 (Time.millisToPosix 0) ]) <|
        Grid.fromList
            [ [ GameCell (MineNeighbourCell 1) Opened, GameCell (MineNeighbourCell 1) Flagged ]
            , [ GameCell (MineNeighbourCell 1) Untouched, GameCell MineCell Opened ]
            ]
    )


gameHistoryEncoderTest : Test
gameHistoryEncoderTest =
    describe "Testing the encoding to JSON String"
        [ test "Empty entries should generate correct uptodate version" <|
            \_ -> GameInternal.encodeFinishedGameHistory (Tuple.first emptyHistoryToEncodedVersion01) |> Expect.equal (Tuple.second emptyHistoryToEncodedVersion01)
        ]


emptyHistoryToEncodedVersion01 : ( List FinishedGameHistoryEntry, String )
emptyHistoryToEncodedVersion01 =
    ( []
    , """
    { "version": 1, "entries": [] }
    """
        |> String.replace "\t" ""
        |> String.replace "\n" ""
        |> String.replace " " ""
    )


gameLogicTests : Test
gameLogicTests =
    describe "Game Logic Updates"
        [ test "Loss Scenario: Clicking a mine results in Lost game state" <|
            \_ ->
                let
                    -- 2x2 grid with mine at 0,0
                    grid =
                        Grid.fromList
                            [ [ GameCell MineCell Untouched, GameCell (MineNeighbourCell 1) Untouched ]
                            , [ GameCell (MineNeighbourCell 1) Untouched, GameCell EmptyCell Untouched ]
                            ]
                            |> Maybe.withDefault (Grid.repeat 2 2 (GameCell EmptyCell Untouched))

                    updatedGrid =
                        GameInternal.openCell { x = 0, y = 0 } grid
                in
                Expect.equal True (GameInternal.isAMineExploded updatedGrid)
        , test "Win Scenario: Opening the last safe cell results in Won game state" <|
            \_ ->
                let
                    -- 2x2 grid with mine at 0,0 and all others opened except 0,1
                    grid =
                        Grid.fromList
                            [ [ GameCell MineCell Untouched, GameCell (MineNeighbourCell 1) Untouched ]
                            , [ GameCell (MineNeighbourCell 1) Opened, GameCell EmptyCell Opened ]
                            ]
                            |> Maybe.withDefault (Grid.repeat 2 2 (GameCell EmptyCell Untouched))

                    updatedGrid =
                        GameInternal.openCell { x = 1, y = 0 } grid
                in
                Expect.equal True (GameInternal.areAllNoMineFieldsRevealed updatedGrid)
        , test "Flood Fill: Clicking an empty cell opens surrounding cells" <|
            \_ ->
                let
                    -- 3x3 grid with mines on right column, empty on left column
                    grid =
                        Grid.fromList
                            [ [ GameCell EmptyCell Untouched, GameCell (MineNeighbourCell 1) Untouched, GameCell MineCell Untouched ]
                            , [ GameCell EmptyCell Untouched, GameCell (MineNeighbourCell 1) Untouched, GameCell MineCell Untouched ]
                            , [ GameCell EmptyCell Untouched, GameCell (MineNeighbourCell 1) Untouched, GameCell MineCell Untouched ]
                            ]
                            |> Maybe.withDefault (Grid.repeat 3 3 (GameCell EmptyCell Untouched))

                    updatedGrid =
                        GameInternal.openCell { x = 0, y = 0 } grid
                in
                Expect.all
                    [ \_ -> Expect.equal (Just Opened) (cellStatusAt 0 0 updatedGrid)
                    , \_ -> Expect.equal (Just Opened) (cellStatusAt 0 1 updatedGrid)
                    , \_ -> Expect.equal (Just Opened) (cellStatusAt 0 2 updatedGrid)
                    , \_ -> Expect.equal (Just Opened) (cellStatusAt 1 0 updatedGrid)
                    , \_ -> Expect.equal (Just Opened) (cellStatusAt 1 1 updatedGrid)
                    , \_ -> Expect.equal (Just Opened) (cellStatusAt 1 2 updatedGrid)
                    , \_ -> Expect.equal (Just Untouched) (cellStatusAt 2 0 updatedGrid)
                    ]
                    ()
        , test "Flagging: Flagging a cell in flag mode changes its state to Flagged" <|
            \_ ->
                let
                    grid =
                        Grid.repeat 2 2 (GameCell EmptyCell Untouched)

                    updatedGrid =
                        GameInternal.flagCell { x = 0, y = 0 } grid
                in
                Expect.equal (Just Flagged)
                    (Grid.get ( 0, 0 ) updatedGrid |> Maybe.map (\(GameCell _ status) -> status))
        , test "Unflagging: Clicking a flagged cell in flag mode changes its state to Untouched" <|
            \_ ->
                let
                    grid =
                        Grid.repeat 2 2 (GameCell EmptyCell Untouched)
                            |> Grid.set ( 0, 0 ) (GameCell EmptyCell Flagged)

                    updatedGrid =
                        GameInternal.flagCell { x = 0, y = 0 } grid
                in
                Expect.equal (Just Untouched)
                    (Grid.get ( 0, 0 ) updatedGrid |> Maybe.map (\(GameCell _ status) -> status))
        ]


cellStatusAt : Int -> Int -> PlayGameGrid -> Maybe CellStatus
cellStatusAt x y grid =
    Grid.get ( x, y ) grid
        |> Maybe.map (\(GameCell _ status) -> status)


chordingTests : Test
chordingTests =
    let
        chordingSuite label action =
            let
                -- 3x3 grid with mine at (0,0) and opened MineNeighbourCell 1 at (1,0)
                baseGrid =
                    Game.createPlayGameGrid 3 3 [ ( 0, 0 ) ]
                        |> Grid.set ( 1, 0 ) (GameCell (MineNeighbourCell 1) Opened)
            in
            describe ("Chording via " ++ label)
                [ test "exact flag count opens all untouched neighbours" <|
                    \_ ->
                        let
                            grid =
                                baseGrid
                                    |> Grid.set ( 0, 0 ) (GameCell MineCell Flagged)

                            updated =
                                action { x = 1, y = 0 } grid
                        in
                        Expect.all
                            [ \_ -> Expect.equal (Just Flagged) (cellStatusAt 0 0 updated)
                            , \_ -> Expect.equal (Just Opened) (cellStatusAt 0 1 updated)
                            , \_ -> Expect.equal (Just Opened) (cellStatusAt 1 1 updated)
                            , \_ -> Expect.equal (Just Opened) (cellStatusAt 2 0 updated)
                            , \_ -> Expect.equal (Just Opened) (cellStatusAt 2 1 updated)
                            , \_ -> Expect.equal False (GameInternal.isAMineExploded updated)
                            ]
                            ()
                , test "too few flags is a no-op" <|
                    \_ ->
                        action { x = 1, y = 0 } baseGrid
                            |> Expect.equal baseGrid
                , test "too many flags is a no-op" <|
                    \_ ->
                        let
                            grid =
                                baseGrid
                                    |> Grid.set ( 0, 0 ) (GameCell MineCell Flagged)
                                    |> Grid.set ( 2, 0 ) (GameCell EmptyCell Flagged)
                        in
                        action { x = 1, y = 0 } grid
                            |> Expect.equal grid
                , test "misflagged mine opens the real mine and explodes" <|
                    \_ ->
                        let
                            grid =
                                baseGrid
                                    |> Grid.set ( 2, 0 ) (GameCell EmptyCell Flagged)

                            updated =
                                action { x = 1, y = 0 } grid
                        in
                        Expect.all
                            [ \_ -> Expect.equal True (GameInternal.isAMineExploded updated)
                            , \_ -> Expect.equal (Just Opened) (cellStatusAt 0 0 updated)
                            , \_ -> Expect.equal (Just Flagged) (cellStatusAt 2 0 updated)
                            ]
                            ()
                , test "chording into an EmptyCell triggers recursive flood fill" <|
                    \_ ->
                        let
                            -- 4x4 grid with mine at (0,0), chord at (1,0) opens EmptyCell at (2,0),
                            -- which recursively opens the rest of the safe board.
                            floodGrid =
                                Game.createPlayGameGrid 4 4 [ ( 0, 0 ) ]
                                    |> Grid.set ( 0, 0 ) (GameCell MineCell Flagged)
                                    |> Grid.set ( 1, 0 ) (GameCell (MineNeighbourCell 1) Opened)

                            updated =
                                action { x = 1, y = 0 } floodGrid
                        in
                        Expect.all
                            [ \_ -> Expect.equal False (GameInternal.isAMineExploded updated)
                            , \_ -> Expect.equal True (GameInternal.areAllNoMineFieldsRevealed updated)
                            , \_ -> Expect.equal (Just Opened) (cellStatusAt 3 3 updated)
                            , \_ -> Expect.equal (Just Flagged) (cellStatusAt 0 0 updated)
                            ]
                            ()
                ]
    in
    describe "Chording"
        [ chordingSuite "openCell" GameInternal.openCell
        , chordingSuite "flagCell" GameInternal.flagCell
        ]


cellEdgeCaseTests : Test
cellEdgeCaseTests =
    describe "openCell and flagCell edge cases"
        [ test "openCell on a Flagged cell is a no-op" <|
            \_ ->
                let
                    grid =
                        Grid.repeat 2 2 (GameCell MineCell Untouched)
                            |> Grid.set ( 0, 0 ) (GameCell MineCell Flagged)
                in
                GameInternal.openCell { x = 0, y = 0 } grid
                    |> Expect.equal grid
        , test "openCell on an opened EmptyCell is a no-op" <|
            \_ ->
                let
                    grid =
                        Grid.repeat 2 2 (GameCell EmptyCell Untouched)
                            |> Grid.set ( 0, 0 ) (GameCell EmptyCell Opened)
                in
                GameInternal.openCell { x = 0, y = 0 } grid
                    |> Expect.equal grid
        , test "openCell with out-of-bounds coordinates is a no-op" <|
            \_ ->
                let
                    grid =
                        Grid.repeat 2 2 (GameCell EmptyCell Untouched)
                in
                Expect.all
                    [ \_ -> GameInternal.openCell { x = -1, y = 0 } grid |> Expect.equal grid
                    , \_ -> GameInternal.openCell { x = 2, y = 0 } grid |> Expect.equal grid
                    , \_ -> GameInternal.openCell { x = 0, y = -1 } grid |> Expect.equal grid
                    , \_ -> GameInternal.openCell { x = 0, y = 2 } grid |> Expect.equal grid
                    ]
                    ()
        , test "flagCell with out-of-bounds coordinates is a no-op" <|
            \_ ->
                let
                    grid =
                        Grid.repeat 2 2 (GameCell EmptyCell Untouched)
                in
                Expect.all
                    [ \_ -> GameInternal.flagCell { x = -1, y = 0 } grid |> Expect.equal grid
                    , \_ -> GameInternal.flagCell { x = 2, y = 0 } grid |> Expect.equal grid
                    , \_ -> GameInternal.flagCell { x = 0, y = -1 } grid |> Expect.equal grid
                    , \_ -> GameInternal.flagCell { x = 0, y = 2 } grid |> Expect.equal grid
                    ]
                    ()
        , test "flagCell on an opened EmptyCell is a no-op" <|
            \_ ->
                let
                    grid =
                        Grid.repeat 2 2 (GameCell EmptyCell Untouched)
                            |> Grid.set ( 0, 0 ) (GameCell EmptyCell Opened)
                in
                GameInternal.flagCell { x = 0, y = 0 } grid
                    |> Expect.equal grid
        ]


predicateTests : Test
predicateTests =
    describe "Win and loss predicates"
        [ test "isAMineExploded is False for untouched and flagged mines, True only for opened mine" <|
            \_ ->
                let
                    untouchedMine =
                        Grid.repeat 2 2 (GameCell MineCell Untouched)

                    flaggedMine =
                        Grid.repeat 2 2 (GameCell MineCell Flagged)

                    openedMine =
                        untouchedMine
                            |> Grid.set ( 1, 1 ) (GameCell MineCell Opened)
                in
                Expect.all
                    [ \_ -> GameInternal.isAMineExploded untouchedMine |> Expect.equal False
                    , \_ -> GameInternal.isAMineExploded flaggedMine |> Expect.equal False
                    , \_ -> GameInternal.isAMineExploded openedMine |> Expect.equal True
                    ]
                    ()
        , test "areAllNoMineFieldsRevealed is False when any safe cell is untouched or flagged" <|
            \_ ->
                let
                    untouchedEmpty =
                        Grid.fromList
                            [ [ GameCell MineCell Flagged, GameCell (MineNeighbourCell 1) Opened ]
                            , [ GameCell (MineNeighbourCell 1) Opened, GameCell EmptyCell Untouched ]
                            ]

                    flaggedEmpty =
                        Grid.fromList
                            [ [ GameCell MineCell Untouched, GameCell (MineNeighbourCell 1) Opened ]
                            , [ GameCell (MineNeighbourCell 1) Opened, GameCell EmptyCell Flagged ]
                            ]

                    flaggedNeighbour =
                        Grid.fromList
                            [ [ GameCell MineCell Untouched, GameCell (MineNeighbourCell 1) Flagged ]
                            , [ GameCell (MineNeighbourCell 1) Opened, GameCell EmptyCell Opened ]
                            ]
                in
                Expect.all
                    [ \_ -> untouchedEmpty |> Maybe.map GameInternal.areAllNoMineFieldsRevealed |> Expect.equal (Just False)
                    , \_ -> flaggedEmpty |> Maybe.map GameInternal.areAllNoMineFieldsRevealed |> Expect.equal (Just False)
                    , \_ -> flaggedNeighbour |> Maybe.map GameInternal.areAllNoMineFieldsRevealed |> Expect.equal (Just False)
                    ]
                    ()
        , test "areAllNoMineFieldsRevealed is True when all safe cells are opened regardless of mine flag status" <|
            \_ ->
                let
                    minesUntouched =
                        Grid.fromList
                            [ [ GameCell MineCell Untouched, GameCell (MineNeighbourCell 1) Opened ]
                            , [ GameCell MineCell Untouched, GameCell (MineNeighbourCell 2) Opened ]
                            ]

                    minesFlagged =
                        Grid.fromList
                            [ [ GameCell MineCell Flagged, GameCell (MineNeighbourCell 1) Opened ]
                            , [ GameCell MineCell Flagged, GameCell (MineNeighbourCell 2) Opened ]
                            ]

                    minesMixed =
                        Grid.fromList
                            [ [ GameCell MineCell Flagged, GameCell (MineNeighbourCell 1) Opened ]
                            , [ GameCell MineCell Untouched, GameCell (MineNeighbourCell 2) Opened ]
                            ]
                in
                Expect.all
                    [ \_ -> minesUntouched |> Maybe.map GameInternal.areAllNoMineFieldsRevealed |> Expect.equal (Just True)
                    , \_ -> minesFlagged |> Maybe.map GameInternal.areAllNoMineFieldsRevealed |> Expect.equal (Just True)
                    , \_ -> minesMixed |> Maybe.map GameInternal.areAllNoMineFieldsRevealed |> Expect.equal (Just True)
                    ]
                    ()
        ]


pureHelperTests : Test
pureHelperTests =
    describe "Pure helper functions"
        [ test "calculateElapsedTimeMillis handles empty, single segment, and multiple segments" <|
            \_ ->
                Expect.all
                    [ \_ -> GameInternal.calculateElapsedTimeMillis [] |> Expect.equal 0
                    , \_ ->
                        GameInternal.calculateElapsedTimeMillis
                            [ ( Time.millisToPosix 1000, Time.millisToPosix 4500 ) ]
                            |> Expect.equal 3500
                    , \_ ->
                        GameInternal.calculateElapsedTimeMillis
                            [ ( Time.millisToPosix 10000, Time.millisToPosix 13000 )
                            , ( Time.millisToPosix 2000, Time.millisToPosix 6000 )
                            ]
                            |> Expect.equal 7000
                    ]
                    ()
        , test "millisToString handles 0:00, sub-second truncation, zero-padding, 0:59, 1:00, >10 minutes, and >=1 hour" <|
            \_ ->
                Expect.all
                    [ \_ -> GameInternal.millisToString 0 |> Expect.equal "0:00"
                    , \_ -> GameInternal.millisToString 999 |> Expect.equal "0:00"
                    , \_ -> GameInternal.millisToString 5000 |> Expect.equal "0:05"
                    , \_ -> GameInternal.millisToString 59000 |> Expect.equal "0:59"
                    , \_ -> GameInternal.millisToString 60000 |> Expect.equal "1:00"
                    , \_ -> GameInternal.millisToString 605000 |> Expect.equal "10:05"
                    , \_ -> GameInternal.millisToString 3661000 |> Expect.equal "61:01"
                    ]
                    ()
        , test "playGameGridToPlaygroundDefinition returns cols, rows, and mine count" <|
            \_ ->
                Game.createPlayGameGrid 5 4 [ ( 0, 0 ), ( 4, 3 ), ( 2, 1 ) ]
                    |> GameInternal.playGameGridToPlaygroundDefinition
                    |> Expect.equal { cols = 5, rows = 4, mines = 3 }
        , test "calculateFlaggedCellsAroundCoordinate counts only neighbouring flagged cells" <|
            \_ ->
                let
                    grid =
                        Grid.repeat 3 3 (GameCell EmptyCell Untouched)
                            |> Grid.set ( 1, 1 ) (GameCell EmptyCell Flagged)
                            |> Grid.set ( 0, 0 ) (GameCell EmptyCell Flagged)
                            |> Grid.set ( 2, 1 ) (GameCell EmptyCell Flagged)
                            |> Grid.set ( 1, 2 ) (GameCell MineCell Flagged)
                in
                Expect.all
                    [ \_ -> GameInternal.calculateFlaggedCellsAroundCoordinate { x = 1, y = 1 } grid |> Expect.equal 3
                    , \_ -> GameInternal.calculateFlaggedCellsAroundCoordinate { x = 0, y = 0 } grid |> Expect.equal 1
                    , \_ -> GameInternal.calculateFlaggedCellsAroundCoordinate { x = 0, y = 2 } grid |> Expect.equal 2
                    , \_ ->
                        GameInternal.calculateFlaggedCellsAroundCoordinate { x = 1, y = 1 } (Grid.repeat 3 3 (GameCell EmptyCell Untouched))
                            |> Expect.equal 0
                    ]
                    ()
        , test "calculateNeighbourCoordinates returns all 8 surrounding coordinates" <|
            \_ ->
                let
                    coords =
                        GameInternal.calculateNeighbourCoordinates { x = 3, y = 4 }
                in
                Expect.all
                    [ \_ -> List.length coords |> Expect.equal 8
                    , \_ ->
                        coords
                            |> List.map (\c -> ( c.x, c.y ))
                            |> Set.fromList
                            |> Expect.equal
                                (Set.fromList
                                    [ ( 2, 3 )
                                    , ( 2, 4 )
                                    , ( 2, 5 )
                                    , ( 3, 3 )
                                    , ( 3, 5 )
                                    , ( 4, 3 )
                                    , ( 4, 4 )
                                    , ( 4, 5 )
                                    ]
                                )
                    ]
                    ()
        ]


countMinesInGrid : PlayGameGrid -> Int
countMinesInGrid =
    Grid.foldl
        (\cell acc ->
            case cell of
                GameCell MineCell _ ->
                    acc + 1

                _ ->
                    acc
        )
        0


countAdjacentMines : Int -> Int -> PlayGameGrid -> Int
countAdjacentMines x y grid =
    GameInternal.calculateNeighbourCoordinates { x = x, y = y }
        |> List.filter
            (\c ->
                case Grid.get ( c.x, c.y ) grid of
                    Just (GameCell MineCell _) ->
                        True

                    _ ->
                        False
            )
        |> List.length


verifyGeneratedGridInvariants : InitGameData -> Coordinate -> PlayGameGrid -> Expect.Expectation
verifyGeneratedGridInvariants initData clickCoord grid =
    let
        safeArea =
            List.range (clickCoord.x - 1) (clickCoord.x + 1)
                |> List.concatMap (\x -> List.map (\y -> ( x, y )) (List.range (clickCoord.y - 1) (clickCoord.y + 1)))
                |> Set.fromList

        cellChecks =
            Grid.indexedMap
                (\x y cell ->
                    let
                        adjacent =
                            countAdjacentMines x y grid
                    in
                    case cell of
                        GameCell MineCell _ ->
                            not (Set.member ( x, y ) safeArea)

                        GameCell (MineNeighbourCell n) _ ->
                            n == adjacent && n > 0

                        GameCell EmptyCell _ ->
                            adjacent == 0
                )
                grid
                |> Grid.foldl (&&) True
    in
    Expect.all
        [ \_ -> countMinesInGrid grid |> Expect.equal initData.mines
        , \_ -> cellStatusAt clickCoord.x clickCoord.y grid |> Expect.equal (Just Opened)
        , \_ -> cellChecks |> Expect.equal True
        ]
        ()


gridGenerationInvariantTests : Test
gridGenerationInvariantTests =
    describe "generatePlayGameGrid invariants"
        [ test "deterministic Random.step satisfies all invariants on 8x8 board with 10 mines" <|
            \_ ->
                let
                    initData =
                        { grid = Grid.repeat 8 8 InitGameCell, mines = 10 }

                    clickCoord =
                        { x = 3, y = 4 }

                    ( generated, _ ) =
                        Random.step (Game.generatePlayGameGrid initData clickCoord) (Random.initialSeed 42)
                in
                verifyGeneratedGridInvariants initData clickCoord generated
        , fuzz3
            (intRange 0 7)
            (intRange 0 7)
            (intRange 1 10000)
            "fuzz: generated 8x8 grid preserves mine count, safe 3x3 area, opened click, and accurate neighbour counts"
          <|
            \x y seed ->
                let
                    initData =
                        { grid = Grid.repeat 8 8 InitGameCell, mines = 15 }

                    clickCoord =
                        { x = x, y = y }

                    ( generated, _ ) =
                        Random.step (Game.generatePlayGameGrid initData clickCoord) (Random.initialSeed seed)
                in
                verifyGeneratedGridInvariants initData clickCoord generated
        , fuzz2
            (intRange 1 16)
            (intRange 1 10000)
            "fuzz: 5x5 grid satisfies invariants for all valid mine counts outside 3x3 area"
          <|
            \mines seed ->
                let
                    initData =
                        { grid = Grid.repeat 5 5 InitGameCell, mines = mines }

                    clickCoord =
                        { x = 2, y = 2 }

                    ( generated, _ ) =
                        Random.step (Game.generatePlayGameGrid initData clickCoord) (Random.initialSeed seed)
                in
                verifyGeneratedGridInvariants initData clickCoord generated
        ]


type alias TestModel =
    { game : Maybe GameModel
    , playedGameHistory : List FinishedGameHistoryEntry
    , currentView : View
    , runningGameSalt : String
    }


makeTestModel : View -> GameModel -> TestModel
makeTestModel currentView gameModel =
    { game = Just gameModel
    , playedGameHistory = []
    , currentView = currentView
    , runningGameSalt = "test-salt"
    }


samplePlayGrid : PlayGameGrid
samplePlayGrid =
    -- 2x2 grid with mine at (0,0), safe cells at (1,0), (0,1), (1,1)
    Game.createPlayGameGrid 2 2 [ ( 0, 0 ) ]


runningGameModel : GameModel
runningGameModel =
    { gameBoardStatus = RunningGame samplePlayGrid
    , gameInteractionMode = Reveal
    , gameRunningTimes = []
    , gamePauseResumeState = Resumed 1
    , lastClockTick = Time.millisToPosix 0
    }


stateMachineTests : Test
stateMachineTests =
    describe "Game.Game state machine and keyboard shortcuts"
        [ test "sanitizePlaygroundDefinition clamps min size to 4x4 and mines to [1, cols*rows-1]" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        Game.sanitizePlaygroundDefinition { cols = 1, rows = 2, mines = 0 }
                            |> Expect.equal { cols = 4, rows = 4, mines = 1 }
                    , \_ ->
                        Game.sanitizePlaygroundDefinition { cols = 3, rows = 3, mines = -5 }
                            |> Expect.equal { cols = 4, rows = 4, mines = 1 }
                    , \_ ->
                        Game.sanitizePlaygroundDefinition { cols = 4, rows = 4, mines = 999 }
                            |> Expect.equal { cols = 4, rows = 4, mines = 15 }
                    , \_ ->
                        Game.sanitizePlaygroundDefinition { cols = 8, rows = 8, mines = 10 }
                            |> Expect.equal { cols = 8, rows = 8, mines = 10 }
                    ]
                    ()
        , test "initModel creates WaitOnStart model with sanitized dimensions and Paused state" <|
            \_ ->
                let
                    initialized =
                        Game.initModel { cols = 2, rows = 3, mines = 99 }
                in
                Expect.all
                    [ \_ -> initialized.gameInteractionMode |> Expect.equal Reveal
                    , \_ -> initialized.gameRunningTimes |> Expect.equal []
                    , \_ -> initialized.gamePauseResumeState |> Expect.equal Paused
                    , \_ -> initialized.lastClockTick |> Expect.equal (Time.millisToPosix 0)
                    , \_ ->
                        case initialized.gameBoardStatus of
                            WaitOnStart initData ->
                                Expect.all
                                    [ \_ -> Grid.width initData.grid |> Expect.equal 4
                                    , \_ -> Grid.height initData.grid |> Expect.equal 4
                                    , \_ -> initData.mines |> Expect.equal 15
                                    ]
                                    ()

                            _ ->
                                Expect.fail "Expected WaitOnStart gameBoardStatus"
                    ]
                    ()
        , test "StartGame sets RunningGame, empty running times, and Resumed 1" <|
            \_ ->
                let
                    initGame =
                        Game.initModel { cols = 4, rows = 4, mines = 3 }

                    ( updated, _ ) =
                        Game.update (StartGame samplePlayGrid) initGame (makeTestModel Game initGame)
                in
                updated.game
                    |> Expect.equal
                        (Just
                            { initGame
                                | gameBoardStatus = RunningGame samplePlayGrid
                                , gameRunningTimes = []
                                , gamePauseResumeState = Resumed 1
                            }
                        )
        , test "ToogleGameCellInteractionMode toggles Reveal <-> Flag" <|
            \_ ->
                let
                    ( flaggedModel, _ ) =
                        Game.update ToogleGameCellInteractionMode runningGameModel (makeTestModel Game runningGameModel)

                    flaggedGame =
                        flaggedModel.game |> Maybe.withDefault runningGameModel

                    ( revealedModel, _ ) =
                        Game.update ToogleGameCellInteractionMode flaggedGame flaggedModel
                in
                Expect.all
                    [ \_ -> flaggedGame.gameInteractionMode |> Expect.equal Flag
                    , \_ -> revealedModel.game |> Maybe.map .gameInteractionMode |> Expect.equal (Just Reveal)
                    ]
                    ()
        , test "ToogleGamePause toggles Resumed n <-> Paused" <|
            \_ ->
                let
                    ( pausedModel, _ ) =
                        Game.update ToogleGamePause runningGameModel (makeTestModel Game runningGameModel)

                    pausedGame =
                        pausedModel.game |> Maybe.withDefault runningGameModel

                    ( resumedModel, _ ) =
                        Game.update ToogleGamePause pausedGame pausedModel
                in
                Expect.all
                    [ \_ -> pausedGame.gamePauseResumeState |> Expect.equal Paused
                    , \_ -> resumedModel.game |> Maybe.map .gamePauseResumeState |> Expect.equal (Just (Resumed 1))
                    ]
                    ()
        , test "ClockTick maintains pause/resume time segments and ignores Paused or FinishedGame" <|
            \_ ->
                let
                    t1 =
                        Time.millisToPosix 1000

                    t2 =
                        Time.millisToPosix 2500

                    t3 =
                        Time.millisToPosix 5000

                    t4 =
                        Time.millisToPosix 7000

                    m0 =
                        makeTestModel Game runningGameModel

                    ( m1, _ ) =
                        Game.update (ClockTick t1) runningGameModel m0

                    g1 =
                        m1.game |> Maybe.withDefault runningGameModel

                    ( m2, _ ) =
                        Game.update (ClockTick t2) g1 m1

                    g2 =
                        m2.game |> Maybe.withDefault g1

                    ( mPaused, _ ) =
                        Game.update ToogleGamePause g2 m2

                    gPaused =
                        mPaused.game |> Maybe.withDefault g2

                    ( mIgnoredPausedTick, _ ) =
                        Game.update (ClockTick t3) gPaused mPaused

                    ( mResumed, _ ) =
                        Game.update ToogleGamePause gPaused mPaused

                    gResumed =
                        mResumed.game |> Maybe.withDefault gPaused

                    ( m3, _ ) =
                        Game.update (ClockTick t3) gResumed mResumed

                    g3 =
                        m3.game |> Maybe.withDefault gResumed

                    ( m4, _ ) =
                        Game.update (ClockTick t4) g3 m3

                    finishedGame =
                        { runningGameModel | gameBoardStatus = FinishedGame samplePlayGrid Won 1000 }

                    ( mFinishedTick, _ ) =
                        Game.update (ClockTick t4) finishedGame (makeTestModel Game finishedGame)
                in
                Expect.all
                    [ \_ -> g1.gameRunningTimes |> Expect.equal [ ( t1, t1 ) ]
                    , \_ -> g1.lastClockTick |> Expect.equal t1
                    , \_ -> g2.gameRunningTimes |> Expect.equal [ ( t1, t2 ) ]
                    , \_ -> g2.lastClockTick |> Expect.equal t2
                    , \_ -> mIgnoredPausedTick.game |> Maybe.map .gameRunningTimes |> Expect.equal (Just [ ( t1, t2 ) ])
                    , \_ -> mIgnoredPausedTick.game |> Maybe.map .lastClockTick |> Expect.equal (Just t2)
                    , \_ -> gResumed.gamePauseResumeState |> Expect.equal (Resumed 2)
                    , \_ -> g3.gameRunningTimes |> Expect.equal [ ( t3, t3 ), ( t1, t2 ) ]
                    , \_ -> g3.lastClockTick |> Expect.equal t3
                    , \_ -> m4.game |> Maybe.map .gameRunningTimes |> Expect.equal (Just [ ( t3, t4 ), ( t1, t2 ) ])
                    , \_ -> m4.game |> Maybe.map .lastClockTick |> Expect.equal (Just t4)
                    , \_ -> mFinishedTick.game |> Expect.equal (Just finishedGame)
                    ]
                    ()
        , test "ClickOnGameCell is ignored while Paused" <|
            \_ ->
                let
                    pausedGame =
                        { runningGameModel | gamePauseResumeState = Paused }

                    model =
                        makeTestModel Game pausedGame

                    ( updated, _ ) =
                        Game.update (ClickOnGameCell { x = 0, y = 0 }) pausedGame model
                in
                updated |> Expect.equal model
        , test "ClickOnGameCell losing transitions to FinishedGame Lost and prepends to history" <|
            \_ ->
                let
                    existingEntry =
                        FinishedGameHistoryEntry samplePlayGrid Won 999 (Time.millisToPosix 10)

                    game =
                        { runningGameModel
                            | gameRunningTimes = [ ( Time.millisToPosix 1000, Time.millisToPosix 4000 ) ]
                            , lastClockTick = Time.millisToPosix 4000
                        }

                    model =
                        { game = Just game
                        , playedGameHistory = [ existingEntry ]
                        , currentView = Game
                        , runningGameSalt = "test-salt"
                        }

                    ( updated, _ ) =
                        Game.update (ClickOnGameCell { x = 0, y = 0 }) game model
                in
                Expect.all
                    [ \_ ->
                        case updated.game |> Maybe.map .gameBoardStatus of
                            Just (FinishedGame grid result duration) ->
                                Expect.all
                                    [ \_ -> Expect.equal ( Lost, 3000 ) ( result, duration )
                                    , \_ -> cellStatusAt 0 0 grid |> Expect.equal (Just Opened)
                                    ]
                                    ()

                            _ ->
                                Expect.fail "Expected FinishedGame Lost 3000"
                    , \_ -> List.length updated.playedGameHistory |> Expect.equal 2
                    , \_ -> List.head updated.playedGameHistory |> Maybe.map .result |> Expect.equal (Just Lost)
                    , \_ -> List.head updated.playedGameHistory |> Maybe.map .duration |> Expect.equal (Just 3000)
                    , \_ -> List.head updated.playedGameHistory |> Maybe.map .playFinish |> Expect.equal (Just (Time.millisToPosix 4000))
                    , \_ -> List.drop 1 updated.playedGameHistory |> Expect.equal [ existingEntry ]
                    ]
                    ()
        , test "ClickOnGameCell winning transitions to FinishedGame Won and prepends to history" <|
            \_ ->
                let
                    nearlyWonGrid =
                        samplePlayGrid
                            |> Grid.set ( 1, 0 ) (GameCell (MineNeighbourCell 1) Opened)
                            |> Grid.set ( 0, 1 ) (GameCell (MineNeighbourCell 1) Opened)

                    game =
                        { runningGameModel
                            | gameBoardStatus = RunningGame nearlyWonGrid
                            , gameRunningTimes =
                                [ ( Time.millisToPosix 5000, Time.millisToPosix 8500 )
                                , ( Time.millisToPosix 500, Time.millisToPosix 2500 )
                                ]
                            , lastClockTick = Time.millisToPosix 8500
                        }

                    model =
                        makeTestModel Game game

                    ( updated, _ ) =
                        Game.update (ClickOnGameCell { x = 1, y = 1 }) game model
                in
                Expect.all
                    [ \_ ->
                        case updated.game |> Maybe.map .gameBoardStatus of
                            Just (FinishedGame grid result duration) ->
                                Expect.all
                                    [ \_ -> Expect.equal ( Won, 5500 ) ( result, duration )
                                    , \_ -> cellStatusAt 1 1 grid |> Expect.equal (Just Opened)
                                    ]
                                    ()

                            _ ->
                                Expect.fail "Expected FinishedGame Won 5500"
                    , \_ -> List.length updated.playedGameHistory |> Expect.equal 1
                    , \_ -> List.head updated.playedGameHistory |> Maybe.map .result |> Expect.equal (Just Won)
                    , \_ -> List.head updated.playedGameHistory |> Maybe.map .duration |> Expect.equal (Just 5500)
                    , \_ -> List.head updated.playedGameHistory |> Maybe.map .playFinish |> Expect.equal (Just (Time.millisToPosix 8500))
                    ]
                    ()
        , test "NavigationEvent pauses when leaving Game, resumes when returning, and is a no-op for Game -> Game" <|
            \_ ->
                let
                    modelOnGame =
                        makeTestModel Game runningGameModel

                    ( leftToHelp, _ ) =
                        Game.update (NavigationEvent Help) runningGameModel modelOnGame

                    pausedGame =
                        leftToHelp.game |> Maybe.withDefault runningGameModel

                    modelOnHelp =
                        { leftToHelp | currentView = Help }

                    ( returnedToGame, _ ) =
                        Game.update (NavigationEvent Game) pausedGame modelOnHelp

                    ( stayOnGame, _ ) =
                        Game.update (NavigationEvent Game) runningGameModel modelOnGame
                in
                Expect.all
                    [ \_ -> pausedGame.gamePauseResumeState |> Expect.equal Paused
                    , \_ -> returnedToGame.game |> Maybe.map .gamePauseResumeState |> Expect.equal (Just (Resumed 1))
                    , \_ -> stayOnGame.game |> Maybe.map .gamePauseResumeState |> Expect.equal (Just (Resumed 1))
                    ]
                    ()
        , test "leaving a finished game marks it as Paused and returning keeps it, so the end animation plays only once" <|
            \_ ->
                let
                    finishedGameModel =
                        { runningGameModel | gameBoardStatus = FinishedGame samplePlayGrid Won 1000 }

                    ( left, _ ) =
                        Game.update (NavigationEvent Help) finishedGameModel (makeTestModel Game finishedGameModel)

                    ( returned, _ ) =
                        Game.update (NavigationEvent Game)
                            (left.game |> Maybe.withDefault finishedGameModel)
                            { left | currentView = Help }
                in
                returned.game |> Expect.equal (Just { finishedGameModel | gamePauseResumeState = Paused })
        , test "switching between desktop and mobile layout marks a finished game as Paused, so the end animation plays only once" <|
            \_ ->
                let
                    finishedGameModel =
                        { runningGameModel | gameBoardStatus = FinishedGame samplePlayGrid Won 1000 }

                    pauseStateAfter from to gameModel =
                        { device = Device from Landscape, game = Just gameModel }
                            |> Game.setDevice (Device to Landscape)
                            |> .game
                            |> Maybe.map .gamePauseResumeState
                in
                Expect.all
                    [ \_ -> pauseStateAfter Desktop Tablet finishedGameModel |> Expect.equal (Just Paused)
                    , \_ -> pauseStateAfter Phone BigDesktop finishedGameModel |> Expect.equal (Just Paused)
                    , \_ -> pauseStateAfter Desktop BigDesktop finishedGameModel |> Expect.equal (Just (Resumed 1))
                    , \_ -> pauseStateAfter Tablet Phone finishedGameModel |> Expect.equal (Just (Resumed 1))
                    , \_ -> pauseStateAfter Desktop Tablet runningGameModel |> Expect.equal (Just (Resumed 1))
                    ]
                    ()
        , test "toKeyEventMsg maps t/T, p/P, and ignores other or multi-character keys" <|
            \_ ->
                Expect.all
                    [ \_ -> Game.toKeyEventMsg "t" |> Expect.equal ToogleGameCellInteractionMode
                    , \_ -> Game.toKeyEventMsg "T" |> Expect.equal ToogleGameCellInteractionMode
                    , \_ -> Game.toKeyEventMsg "p" |> Expect.equal ToogleGamePause
                    , \_ -> Game.toKeyEventMsg "P" |> Expect.equal ToogleGamePause
                    , \_ -> Game.toKeyEventMsg "a" |> Expect.equal NoUpdate
                    , \_ -> Game.toKeyEventMsg " " |> Expect.equal NoUpdate
                    , \_ -> Game.toKeyEventMsg "Enter" |> Expect.equal NoUpdate
                    , \_ -> Game.toKeyEventMsg "Escape" |> Expect.equal NoUpdate
                    , \_ -> Game.toKeyEventMsg "" |> Expect.equal NoUpdate
                    , \_ -> Game.toKeyEventMsg "tt" |> Expect.equal NoUpdate
                    ]
                    ()
        ]
