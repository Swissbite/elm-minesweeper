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


module RoutingAndStylesTests exposing (..)

import Element exposing (Device, DeviceClass(..), Orientation(..))
import Expect
import Main
import Styles
import Test exposing (..)
import Types exposing (..)
import Url
import Url.Parser as UP


parsePath : String -> Maybe View
parsePath path =
    Url.fromString ("https://example.com" ++ path)
        |> Maybe.andThen (UP.parse Main.viewRouteParser)


routingParserTests : Test
routingParserTests =
    describe "Routing viewRouteParser"
        [ test "parses root path to GameSelection" <|
            \_ ->
                parsePath "/" |> Expect.equal (Just GameSelection)
        , test "parses github prefix without trailing slash to GameSelection" <|
            \_ ->
                parsePath "/elm-minesweeper" |> Expect.equal (Just GameSelection)
        , test "parses github prefix with trailing slash to GameSelection" <|
            \_ ->
                parsePath "/elm-minesweeper/" |> Expect.equal (Just GameSelection)
        , test "parses /game to Game" <|
            \_ ->
                parsePath "/game" |> Expect.equal (Just Game)
        , test "parses /elm-minesweeper/game to Game" <|
            \_ ->
                parsePath "/elm-minesweeper/game" |> Expect.equal (Just Game)
        , test "parses /history without query params to default History view" <|
            \_ ->
                parsePath "/history"
                    |> Expect.equal (Just (History DisplayAll ByPosix Descending))
        , test "parses /history with query params" <|
            \_ ->
                parsePath "/history?orderBy=duration&direction=asc&mode=won"
                    |> Expect.equal (Just (History DisplayWon ByDuration Ascending))
        , test "parses /elm-minesweeper/history without query params" <|
            \_ ->
                parsePath "/elm-minesweeper/history"
                    |> Expect.equal (Just (History DisplayAll ByPosix Descending))
        , test "parses /elm-minesweeper/history with query params" <|
            \_ ->
                parsePath "/elm-minesweeper/history?orderBy=mines&direction=asc&mode=lost"
                    |> Expect.equal (Just (History DisplayLost ByMines Ascending))
        , test "parses /help to Help" <|
            \_ ->
                parsePath "/help" |> Expect.equal (Just Help)
        , test "parses /elm-minesweeper/help to Help" <|
            \_ ->
                parsePath "/elm-minesweeper/help" |> Expect.equal (Just Help)
        , test "returns Nothing for unknown paths" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal Nothing (parsePath "/unknown")
                    , \_ -> Expect.equal Nothing (parsePath "/elm-minesweeper/unknown")
                    , \_ -> Expect.equal Nothing (parsePath "/game/extra")
                    , \_ -> Expect.equal Nothing (parsePath "/history/123")
                    ]
                    ()
        ]


githubPathPrefixTests : Test
githubPathPrefixTests =
    describe "Routing hasGithubPathPrefix"
        [ test "returns True for paths starting with /elm-minesweeper" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal True (Main.hasGithubPathPrefix "/elm-minesweeper")
                    , \_ -> Expect.equal True (Main.hasGithubPathPrefix "/elm-minesweeper/")
                    , \_ -> Expect.equal True (Main.hasGithubPathPrefix "/elm-minesweeper/game")
                    , \_ -> Expect.equal True (Main.hasGithubPathPrefix "/elm-minesweeper/history?mode=won")
                    ]
                    ()
        , test "returns False for paths without the prefix" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal False (Main.hasGithubPathPrefix "/")
                    , \_ -> Expect.equal False (Main.hasGithubPathPrefix "/game")
                    , \_ -> Expect.equal False (Main.hasGithubPathPrefix "")
                    , \_ -> Expect.equal False (Main.hasGithubPathPrefix "elm-minesweeper")
                    ]
                    ()
        ]


deviceOf : DeviceClass -> Device
deviceOf class =
    { class = class, orientation = Portrait }


allBoardSizes : List { cols : Int, rows : Int }
allBoardSizes =
    [ { cols = 8, rows = 8 }
    , { cols = 16, rows = 16 }
    , { cols = 30, rows = 16 }
    , { cols = 30, rows = 30 }
    ]


cellPixelSizeTests : Test
cellPixelSizeTests =
    describe "Styles.cellPixelSize"
        [ test "Phone cells are at least 44px across all board sizes" <|
            \_ ->
                allBoardSizes
                    |> List.map (\size -> \_ -> Styles.cellPixelSize (deviceOf Phone) size |> Expect.atLeast 44)
                    |> (\checks -> Expect.all checks ())
        , test "Tablet cells are at least 44px across all board sizes" <|
            \_ ->
                allBoardSizes
                    |> List.map (\size -> \_ -> Styles.cellPixelSize (deviceOf Tablet) size |> Expect.atLeast 44)
                    |> (\checks -> Expect.all checks ())
        , test "Desktop follows expected size tiers for small, medium, and large boards" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal 44 (Styles.cellPixelSize (deviceOf Desktop) { cols = 8, rows = 8 })
                    , \_ -> Expect.equal 32 (Styles.cellPixelSize (deviceOf Desktop) { cols = 16, rows = 16 })
                    , \_ -> Expect.equal 28 (Styles.cellPixelSize (deviceOf Desktop) { cols = 30, rows = 16 })
                    , \_ -> Expect.equal 28 (Styles.cellPixelSize (deviceOf Desktop) { cols = 30, rows = 30 })
                    , \_ -> Expect.equal 32 (Styles.cellPixelSize (deviceOf Desktop) { cols = 8, rows = 16 })
                    ]
                    ()
        , test "BigDesktop follows expected size tiers for small, medium, and large boards" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal 46 (Styles.cellPixelSize (deviceOf BigDesktop) { cols = 8, rows = 8 })
                    , \_ -> Expect.equal 34 (Styles.cellPixelSize (deviceOf BigDesktop) { cols = 16, rows = 16 })
                    , \_ -> Expect.equal 30 (Styles.cellPixelSize (deviceOf BigDesktop) { cols = 30, rows = 16 })
                    , \_ -> Expect.equal 30 (Styles.cellPixelSize (deviceOf BigDesktop) { cols = 30, rows = 30 })
                    , \_ -> Expect.equal 34 (Styles.cellPixelSize (deviceOf BigDesktop) { cols = 8, rows = 16 })
                    ]
                    ()
        ]
