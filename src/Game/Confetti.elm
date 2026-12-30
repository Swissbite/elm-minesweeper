module Game.Confetti exposing (Particle, overlay, particles)

{-| Decorative confetti rain shown once after a won game.

The motion itself lives in `src/main.css` (`.confetti*`). This module only decides
where, when and how fast each particle falls. The particles are generated once from
a fixed seed, so neither a command nor extra model state is needed.

-}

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

import Element exposing (Element)
import Html exposing (Html)
import Html.Attributes as HA
import Random exposing (Generator)


type alias Particle =
    { leftPermille : Int
    , delayMs : Int
    , durationMs : Int
    , widthPx : Int
    , extraHeightPx : Int
    , color : String
    , isRound : Bool
    , swaysLeft : Bool
    }


particleCount : Int
particleCount =
    70


particles : List Particle
particles =
    List.range 0 (particleCount - 1)
        |> List.foldr (\index -> Random.map2 (::) (particleGenerator index)) (Random.constant [])
        |> (\generator -> Random.step generator (Random.initialSeed 98))
        |> Tuple.first


{-| Every particle gets its own slice of the width, so that the rain has neither gaps
nor clumps. Everything else is independent of the index, otherwise particles that
start one after the other would visibly fall in formation.
-}
particleGenerator : Int -> Generator Particle
particleGenerator index =
    let
        slicePermille =
            maxLeftPermille // particleCount
    in
    Random.map5 Particle
        (Random.int (index * slicePermille) ((index + 1) * slicePermille - 1))
        (Random.int 0 1400)
        (Random.int 2200 3600)
        (Random.int 6 11)
        (Random.int 0 5)
        |> Random.map4 (\color isRound swaysLeft toParticle -> toParticle color isRound swaysLeft)
            colorGenerator
            (Random.weighted ( 1, True ) [ ( 2, False ) ])
            (Random.uniform True [ False ])


{-| Leaves room for the width of a particle at the right edge.
-}
maxLeftPermille : Int
maxLeftPermille =
    980


{-| Confetti colors - a vivid palette kept separate from the theme colors in
Colors.elm, because it is purely decorative and works on both themes.
-}
colorGenerator : Generator String
colorGenerator =
    Random.uniform "#ff6b6b"
        [ "#ffd93d"
        , "#6bcb77"
        , "#4d96ff"
        , "#c77dff"
        , "#ff9a3c"
        , "#ff6bca"
        , "#00c9a7"
        ]


{-| Fills the element it is placed in front of and never catches pointer events.
Hidden via CSS for users who prefer reduced motion.
-}
overlay : Element msg
overlay =
    Element.html <|
        Html.div
            [ HA.class "confetti"
            , HA.attribute "aria-hidden" "true"

            -- Inline, because elm-ui re-enables pointer events for elements in front.
            , HA.style "pointer-events" "none"
            ]
        <|
            List.map particleView particles


{-| The outer element spans the full overlay height, so that translating it by 100%
lets the particle fall exactly through the overlay, whatever the board size is. The
inner element is the visible paper, swaying and tumbling on its way down.
-}
particleView : Particle -> Html msg
particleView p =
    Html.div
        [ HA.class "confetti-fall"
        , HA.style "left" (String.fromFloat (toFloat p.leftPermille / 10) ++ "%")
        , HA.style "animation-delay" (String.fromInt p.delayMs ++ "ms")
        , HA.style "animation-duration" (String.fromInt p.durationMs ++ "ms")
        ]
        [ Html.div
            [ HA.classList
                [ ( "confetti-paper", True )
                , ( "confetti-paper--left", p.swaysLeft )
                ]
            , HA.style "width" (String.fromInt p.widthPx ++ "px")
            , HA.style "height" (String.fromInt (p.widthPx + p.extraHeightPx) ++ "px")
            , HA.style "background-color" p.color
            , HA.style "border-radius"
                (if p.isRound then
                    "50%"

                 else
                    "2px"
                )
            ]
            []
        ]
