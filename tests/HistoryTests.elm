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


module HistoryTests exposing (..)

import Expect
import Game.History as History exposing (GameHistoryQuery)
import Grid
import Test exposing (..)
import Time
import Types exposing (..)
import Url
import Url.Parser as UP exposing ((<?>))


parseQuery : String -> Maybe GameHistoryQuery
parseQuery queryString =
    Url.fromString ("https://example.com/history" ++ queryString)
        |> Maybe.andThen (UP.parse (UP.s "history" <?> History.queryParser))


queryParserTests : Test
queryParserTests =
    describe "Game.History.queryParser"
        [ test "uses defaults when no query parameters are provided" <|
            \_ ->
                parseQuery ""
                    |> Expect.equal (Just { orderBy = ByPosix, orderDirection = Descending, displayMode = DisplayAll })
        , test "parses all valid orderBy values" <|
            \_ ->
                Expect.all
                    [ \_ -> parseQuery "?orderBy=date" |> Maybe.map .orderBy |> Expect.equal (Just ByPosix)
                    , \_ -> parseQuery "?orderBy=size" |> Maybe.map .orderBy |> Expect.equal (Just ByFieldSize)
                    , \_ -> parseQuery "?orderBy=duration" |> Maybe.map .orderBy |> Expect.equal (Just ByDuration)
                    , \_ -> parseQuery "?orderBy=result" |> Maybe.map .orderBy |> Expect.equal (Just ByResult)
                    , \_ -> parseQuery "?orderBy=mines" |> Maybe.map .orderBy |> Expect.equal (Just ByMines)
                    ]
                    ()
        , test "parses all valid direction values" <|
            \_ ->
                Expect.all
                    [ \_ -> parseQuery "?direction=asc" |> Maybe.map .orderDirection |> Expect.equal (Just Ascending)
                    , \_ -> parseQuery "?direction=desc" |> Maybe.map .orderDirection |> Expect.equal (Just Descending)
                    ]
                    ()
        , test "parses all valid mode values" <|
            \_ ->
                Expect.all
                    [ \_ -> parseQuery "?mode=all" |> Maybe.map .displayMode |> Expect.equal (Just DisplayAll)
                    , \_ -> parseQuery "?mode=won" |> Maybe.map .displayMode |> Expect.equal (Just DisplayWon)
                    , \_ -> parseQuery "?mode=lost" |> Maybe.map .displayMode |> Expect.equal (Just DisplayLost)
                    ]
                    ()
        , test "falls back to defaults on unknown query parameter values" <|
            \_ ->
                parseQuery "?orderBy=unknown&direction=sideways&mode=maybe"
                    |> Expect.equal (Just { orderBy = ByPosix, orderDirection = Descending, displayMode = DisplayAll })
        ]


makeEntry : Int -> Int -> Int -> GameResult -> Int -> Int -> FinishedGameHistoryEntry
makeEntry width height mines result duration posixMillis =
    let
        totalCells =
            width * height

        grid =
            Grid.repeat width height (GameCell EmptyCell Opened)
                |> (\g ->
                        List.range 0 (min mines totalCells - 1)
                            |> List.foldl
                                (\idx acc ->
                                    Grid.set ( modBy width idx, idx // width ) (GameCell MineCell Untouched) acc
                                )
                                g
                   )
    in
    { grid = grid
    , result = result
    , duration = duration
    , playFinish = Time.millisToPosix posixMillis
    }


entrySmallFastWon : FinishedGameHistoryEntry
entrySmallFastWon =
    makeEntry 4 4 2 Won 1000 100


entryMediumMidLost : FinishedGameHistoryEntry
entryMediumMidLost =
    makeEntry 6 6 5 Lost 5000 300


entryLargeSlowWon : FinishedGameHistoryEntry
entryLargeSlowWon =
    makeEntry 8 8 10 Won 9000 200


sampleEntries : List FinishedGameHistoryEntry
sampleEntries =
    [ entrySmallFastWon, entryMediumMidLost, entryLargeSlowWon ]


sortAndFilterTests : Test
sortAndFilterTests =
    describe "Game.History.sortAndFilterListByQueryParameter"
        [ test "returns list unchanged when query parameter is Nothing" <|
            \_ ->
                History.sortAndFilterListByQueryParameter Nothing sampleEntries
                    |> Expect.equal sampleEntries
        , test "filters DisplayAll, DisplayWon, and DisplayLost" <|
            \_ ->
                let
                    queryWith mode =
                        Just { orderBy = ByPosix, orderDirection = Ascending, displayMode = mode }
                in
                Expect.all
                    [ \_ ->
                        History.sortAndFilterListByQueryParameter (queryWith DisplayAll) sampleEntries
                            |> List.map (\e -> Time.posixToMillis e.playFinish)
                            |> Expect.equal [ 100, 200, 300 ]
                    , \_ ->
                        History.sortAndFilterListByQueryParameter (queryWith DisplayWon) sampleEntries
                            |> List.map (\e -> Time.posixToMillis e.playFinish)
                            |> Expect.equal [ 100, 200 ]
                    , \_ ->
                        History.sortAndFilterListByQueryParameter (queryWith DisplayLost) sampleEntries
                            |> List.map (\e -> Time.posixToMillis e.playFinish)
                            |> Expect.equal [ 300 ]
                    ]
                    ()
        , test "sorts ByPosix ascending and descending" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        History.sortAndFilterListByQueryParameter (Just { orderBy = ByPosix, orderDirection = Ascending, displayMode = DisplayAll }) sampleEntries
                            |> List.map (\e -> Time.posixToMillis e.playFinish)
                            |> Expect.equal [ 100, 200, 300 ]
                    , \_ ->
                        History.sortAndFilterListByQueryParameter (Just { orderBy = ByPosix, orderDirection = Descending, displayMode = DisplayAll }) sampleEntries
                            |> List.map (\e -> Time.posixToMillis e.playFinish)
                            |> Expect.equal [ 300, 200, 100 ]
                    ]
                    ()
        , test "sorts ByDuration ascending and descending" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        History.sortAndFilterListByQueryParameter (Just { orderBy = ByDuration, orderDirection = Ascending, displayMode = DisplayAll }) sampleEntries
                            |> List.map .duration
                            |> Expect.equal [ 1000, 5000, 9000 ]
                    , \_ ->
                        History.sortAndFilterListByQueryParameter (Just { orderBy = ByDuration, orderDirection = Descending, displayMode = DisplayAll }) sampleEntries
                            |> List.map .duration
                            |> Expect.equal [ 9000, 5000, 1000 ]
                    ]
                    ()
        , test "sorts ByFieldSize ascending and descending" <|
            \_ ->
                let
                    sizes =
                        List.map (\e -> Grid.width e.grid * Grid.height e.grid)
                in
                Expect.all
                    [ \_ ->
                        History.sortAndFilterListByQueryParameter (Just { orderBy = ByFieldSize, orderDirection = Ascending, displayMode = DisplayAll }) sampleEntries
                            |> sizes
                            |> Expect.equal [ 16, 36, 64 ]
                    , \_ ->
                        History.sortAndFilterListByQueryParameter (Just { orderBy = ByFieldSize, orderDirection = Descending, displayMode = DisplayAll }) sampleEntries
                            |> sizes
                            |> Expect.equal [ 64, 36, 16 ]
                    ]
                    ()
        , test "sorts ByMines ascending and descending" <|
            \_ ->
                let
                    mineCounts =
                        List.map
                            (\e ->
                                Grid.foldl
                                    (\cell acc ->
                                        case cell of
                                            GameCell MineCell _ ->
                                                acc + 1

                                            _ ->
                                                acc
                                    )
                                    0
                                    e.grid
                            )
                in
                Expect.all
                    [ \_ ->
                        History.sortAndFilterListByQueryParameter (Just { orderBy = ByMines, orderDirection = Ascending, displayMode = DisplayAll }) sampleEntries
                            |> mineCounts
                            |> Expect.equal [ 2, 5, 10 ]
                    , \_ ->
                        History.sortAndFilterListByQueryParameter (Just { orderBy = ByMines, orderDirection = Descending, displayMode = DisplayAll }) sampleEntries
                            |> mineCounts
                            |> Expect.equal [ 10, 5, 2 ]
                    ]
                    ()
        , test "sorts ByResult ascending (Lost before Won) and descending (Won before Lost)" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        History.sortAndFilterListByQueryParameter (Just { orderBy = ByResult, orderDirection = Ascending, displayMode = DisplayAll }) sampleEntries
                            |> List.map .result
                            |> Expect.equal [ Lost, Won, Won ]
                    , \_ ->
                        History.sortAndFilterListByQueryParameter (Just { orderBy = ByResult, orderDirection = Descending, displayMode = DisplayAll }) sampleEntries
                            |> List.map .result
                            |> Expect.equal [ Won, Won, Lost ]
                    ]
                    ()
        , test "preserves relative order on ties (EQ) across all sort criteria" <|
            \_ ->
                let
                    tiedA =
                        makeEntry 4 4 3 Won 5000 1000

                    tiedB =
                        makeEntry 4 4 3 Won 5000 1000
                            |> (\e -> { e | grid = Grid.set ( 3, 3 ) (GameCell EmptyCell Flagged) e.grid })

                    tiedList =
                        [ tiedA, tiedB ]

                    checkTie orderBy direction =
                        \_ ->
                            History.sortAndFilterListByQueryParameter (Just { orderBy = orderBy, orderDirection = direction, displayMode = DisplayAll }) tiedList
                                |> Expect.equal tiedList
                in
                Expect.all
                    [ checkTie ByPosix Ascending
                    , checkTie ByPosix Descending
                    , checkTie ByDuration Ascending
                    , checkTie ByDuration Descending
                    , checkTie ByFieldSize Ascending
                    , checkTie ByFieldSize Descending
                    , checkTie ByMines Ascending
                    , checkTie ByMines Descending
                    , checkTie ByResult Ascending
                    , checkTie ByResult Descending
                    ]
                    ()
        , test "preserves relative order on ByFieldSize ties with different dimensions (4x9 vs 6x6)" <|
            \_ ->
                let
                    rect4x9 =
                        makeEntry 4 9 3 Won 5000 1000

                    square6x6 =
                        makeEntry 6 6 3 Won 5000 1000

                    equalAreaList =
                        [ rect4x9, square6x6 ]
                in
                Expect.all
                    [ \_ ->
                        History.sortAndFilterListByQueryParameter (Just { orderBy = ByFieldSize, orderDirection = Ascending, displayMode = DisplayAll }) equalAreaList
                            |> Expect.equal equalAreaList
                    , \_ ->
                        History.sortAndFilterListByQueryParameter (Just { orderBy = ByFieldSize, orderDirection = Descending, displayMode = DisplayAll }) equalAreaList
                            |> Expect.equal equalAreaList
                    ]
                    ()
        ]


formattingTests : Test
formattingTests =
    describe "Game.History formatting and direction helpers"
        [ test "formatDate zero-pads days and formats UTC months including Jan and Dec" <|
            \_ ->
                Expect.all
                    [ \_ -> History.formatDate (Time.millisToPosix 0) |> Expect.equal "1970-01-01"
                    , \_ -> History.formatDate (Time.millisToPosix 1704456000000) |> Expect.equal "2024-01-05"
                    , \_ -> History.formatDate (Time.millisToPosix 1707436800000) |> Expect.equal "2024-02-09"
                    , \_ -> History.formatDate (Time.millisToPosix 1734220800000) |> Expect.equal "2024-12-15"
                    , \_ -> History.formatDate (Time.millisToPosix 1767225599000) |> Expect.equal "2025-12-31"
                    , \_ -> History.formatDate (Time.millisToPosix 1767225600000) |> Expect.equal "2026-01-01"
                    ]
                    ()
        , test "formatDuration handles zero-padding, minute rollover, and >10 minutes" <|
            \_ ->
                Expect.all
                    [ \_ -> History.formatDuration 0 |> Expect.equal "0:00"
                    , \_ -> History.formatDuration 999 |> Expect.equal "0:00"
                    , \_ -> History.formatDuration 5000 |> Expect.equal "0:05"
                    , \_ -> History.formatDuration 59000 |> Expect.equal "0:59"
                    , \_ -> History.formatDuration 60000 |> Expect.equal "1:00"
                    , \_ -> History.formatDuration 605000 |> Expect.equal "10:05"
                    , \_ -> History.formatDuration 3661000 |> Expect.equal "61:01"
                    ]
                    ()
        , test "nextOrderDirection toggles same criterion and resets to Ascending for new criterion" <|
            \_ ->
                let
                    ascByDate =
                        { orderBy = ByPosix, orderDirection = Ascending, displayMode = DisplayAll }

                    descByDate =
                        { orderBy = ByPosix, orderDirection = Descending, displayMode = DisplayAll }
                in
                Expect.all
                    [ \_ -> History.nextOrderDirection ascByDate ByPosix |> Expect.equal Descending
                    , \_ -> History.nextOrderDirection descByDate ByPosix |> Expect.equal Ascending
                    , \_ -> History.nextOrderDirection ascByDate ByDuration |> Expect.equal Ascending
                    , \_ -> History.nextOrderDirection descByDate ByMines |> Expect.equal Ascending
                    ]
                    ()
        ]


updateTests : Test
updateTests =
    describe "Game.History.update"
        [ test "DeleteAll clears playedGameHistory" <|
            \_ ->
                let
                    model =
                        { playedGameHistory = sampleEntries
                        , currentView = History DisplayAll ByPosix Descending
                        }

                    ( updated, _ ) =
                        History.update DeleteAll model
                in
                updated.playedGameHistory |> Expect.equal []
        , test "DeleteLost removes lost entries and preserves only won entries" <|
            \_ ->
                let
                    model =
                        { playedGameHistory = sampleEntries
                        , currentView = History DisplayAll ByPosix Descending
                        }

                    ( updated, _ ) =
                        History.update DeleteLost model
                in
                updated.playedGameHistory |> Expect.equal [ entrySmallFastWon, entryLargeSlowWon ]
        , test "SetDisplayMode updates currentView when on History and is a no-op otherwise" <|
            \_ ->
                let
                    historyModel =
                        { playedGameHistory = sampleEntries
                        , currentView = History DisplayAll ByDuration Ascending
                        }

                    otherModel =
                        { playedGameHistory = sampleEntries
                        , currentView = GameSelection
                        }
                in
                Expect.all
                    [ \_ ->
                        History.update (SetDisplayMode DisplayWon) historyModel
                            |> Tuple.first
                            |> .currentView
                            |> Expect.equal (History DisplayWon ByDuration Ascending)
                    , \_ ->
                        History.update (SetDisplayMode DisplayWon) otherModel
                            |> Tuple.first
                            |> Expect.equal otherModel
                    ]
                    ()
        , test "SetOrderBy updates currentView when on History and is a no-op otherwise" <|
            \_ ->
                let
                    historyModel =
                        { playedGameHistory = sampleEntries
                        , currentView = History DisplayLost ByPosix Descending
                        }

                    otherModel =
                        { playedGameHistory = sampleEntries
                        , currentView = Help
                        }
                in
                Expect.all
                    [ \_ ->
                        History.update (SetOrderBy ByMines Ascending) historyModel
                            |> Tuple.first
                            |> .currentView
                            |> Expect.equal (History DisplayLost ByMines Ascending)
                    , \_ ->
                        History.update (SetOrderBy ByMines Ascending) otherModel
                            |> Tuple.first
                            |> Expect.equal otherModel
                    ]
                    ()
        ]
