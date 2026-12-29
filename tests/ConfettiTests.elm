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


module ConfettiTests exposing (..)

import Expect
import Game.Confetti as Confetti
import Set
import Test exposing (..)


confettiTests : Test
confettiTests =
    describe "Confetti particles"
        [ test "stay within the board panel horizontally" <|
            \_ ->
                Confetti.particles
                    |> List.filter (\p -> p.leftPermille < 0 || p.leftPermille > 980)
                    |> Expect.equal []
        , test "cover the whole width: every tenth of the panel gets several particles" <|
            \_ ->
                List.range 0 9
                    |> List.map (\tenth -> Confetti.particles |> List.filter (\p -> p.leftPermille // 100 == tenth) |> List.length)
                    |> List.filter (\count -> count < 4)
                    |> Expect.equal []
        , test "do not start at the same place and time" <|
            \_ ->
                Confetti.particles
                    |> List.map (\p -> ( p.leftPermille, p.delayMs ))
                    |> Set.fromList
                    |> Set.size
                    |> Expect.equal (List.length Confetti.particles)
        , test "are all gone after five seconds, so the finished board is unobstructed" <|
            \_ ->
                Confetti.particles
                    |> List.map (\p -> p.delayMs + p.durationMs)
                    |> List.maximum
                    |> Maybe.withDefault 0
                    |> Expect.atMost 5000
        ]
