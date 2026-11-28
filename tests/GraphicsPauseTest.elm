module GraphicsPauseTest exposing (suite)

{-| While the 3D canvas's WebGL context is lost (`GraphicsLost`) the voyage
is paused: `Tick` does nothing, and the player's inputs do nothing either,
so no cannonball is queued and the sail setting stays as it was. Once the
context is back (`GraphicsRestored`) the inputs work again.
-}

import Dict
import Expect
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.I18n as T
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


step : SailModel -> SailModel
step m =
    Tuple.first (Sail.update (Tick (1000 / 60)) m)


{-| A voyage under way, its guns loaded.
-}
racing : SailModel
racing =
    let
        m =
            List.foldl (\_ x -> step x) (Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing Nothing { available = False, enabled = False } 800 600) (List.range 1 200)
    in
    { m | cannonCooldown = 0 }


apply : List SailMsg -> SailModel -> SailModel
apply msgs m =
    List.foldl (\msg x -> Tuple.first (Sail.update msg x)) m msgs


ticks : Int -> Float -> SailModel -> SailModel
ticks n ms m =
    List.foldl (\_ x -> Tuple.first (Sail.update (Tick ms) x)) m (List.range 1 n)


{-| Every canvas, however often recreated, reports its context lost again.
-}
deadCanvas : SailModel -> SailModel
deadCanvas m0 =
    List.foldl (\_ x -> ticks 5 1000 (apply [ GraphicsLost ] x)) m0 (List.range 1 4)
        |> apply [ GraphicsLost ]
        |> ticks 5 1000


timeoutSuite : Test
timeoutSuite =
    describe "lost graphics time out"
        [ test "no change while the graphics are fine" <|
            \_ ->
                (ticks 600 16 racing).graphics.generation |> Expect.equal racing.graphics.generation
        , test "still lost before the timeout: no new canvas" <|
            \_ ->
                (ticks 4 1000 (apply [ GraphicsLost ] racing)).graphics
                    |> (\g -> ( g.lost, g.generation, g.retries ))
                    |> Expect.equal ( True, racing.graphics.generation, 0 )
        , test "after the timeout a new canvas is made and the pause ends" <|
            \_ ->
                let
                    m =
                        ticks 5 1000 (apply [ GraphicsLost ] racing)
                in
                { generation = m.graphics.generation, retries = m.graphics.retries, lost = m.graphics.lost, simTime = m.simTime }
                    |> Expect.equal { generation = racing.graphics.generation + 1, retries = 1, lost = False, simTime = racing.simTime }
        , test "retries stop after the limit and the player may give up" <|
            \_ ->
                let
                    m =
                        deadCanvas racing
                in
                { generation = m.graphics.generation, retries = m.graphics.retries, gaveUp = Sail.graphicsGaveUp m.graphics, lost = m.graphics.lost }
                    |> Expect.equal { generation = racing.graphics.generation + 3, retries = 3, gaveUp = True, lost = True }
        , test "a new canvas reporting lost again restarts the wait" <|
            \_ ->
                let
                    m =
                        apply [ GraphicsLost ] (ticks 3 1000 (ticks 5 1000 (apply [ GraphicsLost ] racing)))
                in
                ( m.graphics.lostMs, m.graphics.retries ) |> Expect.equal ( 0, 1 )
        , test "after a retry a lost report keeps retries, zeroes lostMs and gives up only after the final wait" <|
            \_ ->
                let
                    retried =
                        ticks 5 1000 (apply [ GraphicsLost ] racing)

                    again =
                        apply [ GraphicsLost ] retried

                    last =
                        List.foldl (\_ x -> ticks 5 1000 (apply [ GraphicsLost ] x)) again (List.range 1 2)
                            |> apply [ GraphicsLost ]
                in
                [ ( again.graphics.retries, again.graphics.lostMs, Sail.graphicsGaveUp again.graphics )
                , ( last.graphics.retries, last.graphics.lostMs, Sail.graphicsGaveUp (ticks 4 1000 last).graphics )
                , ( (ticks 5 1000 last).graphics.retries, (ticks 5 1000 last).graphics.lostMs, Sail.graphicsGaveUp (ticks 5 1000 last).graphics )
                ]
                    |> Expect.equal [ ( 1, 0, False ), ( 3, 0, False ), ( 3, 5000, True ) ]
        , test "restore cancels the timer" <|
            \_ ->
                let
                    m =
                        ticks 100 1000 (apply [ GraphicsLost, GraphicsRestored ] (ticks 4 1000 (apply [ GraphicsLost ] racing)))
                in
                { lost = m.graphics.lost, lostMs = m.graphics.lostMs, retries = m.graphics.retries, generation = m.graphics.generation }
                    |> Expect.equal { lost = False, lostMs = 0, retries = 0, generation = racing.graphics.generation + 1 }
        , test "restore after a retry resets the retries" <|
            \_ ->
                let
                    m =
                        apply [ GraphicsRestored ] (ticks 5 1000 (apply [ GraphicsLost ] racing))
                in
                ( m.graphics.lost, m.graphics.retries ) |> Expect.equal ( False, 0 )
        , test "a repeated GraphicsLost after giving up keeps the give-up state" <|
            \_ ->
                let
                    m =
                        deadCanvas racing

                    again =
                        apply [ GraphicsLost ] m
                in
                ( Sail.graphicsGaveUp again.graphics, again.graphics.lostMs )
                    |> Expect.equal ( True, m.graphics.lostMs )
        , test "the give-up view shows the failure text and a Back to boats control" <|
            \_ ->
                let
                    view =
                        Sail.viewSail (deadCanvas racing)
                            { onReturnToShipyard = ReturnToShipyard
                            , onRestartCourse = ReturnToShipyard
                            , onNewMap = ReturnToShipyard
                            , meshFor = \_ -> Nothing
                            , remoteShip = \_ -> { mesh = Nothing, loading = False }
                            , props = Dict.empty
                            }
                            |> Query.fromHtml
                in
                Expect.all
                    [ Query.has [ Selector.text (T.graphicsFailed En) ]
                    , Query.find [ Selector.attribute (Attr.attribute "data-testid" "graphics-exit") ]
                        >> Query.has [ Selector.text (T.backToBoats En) ]
                    ]
                    view
        , test "leaving is still possible once given up" <|
            \_ ->
                let
                    m =
                        deadCanvas racing
                in
                Sail.update ReturnToShipyard m |> Expect.equal ( m, Cmd.none )
        ]


suite : Test
suite =
    describe "graphics loss"
        [ pauseSuite, timeoutSuite ]


pauseSuite : Test
pauseSuite =
    describe "inputs while the graphics are lost"
        [ test "a voyage under way fires" <|
            \_ ->
                List.length (apply [ FireCannons ] racing).cannonballs
                    |> Expect.greaterThan (List.length racing.cannonballs)
        , test "a voyage under way raises and lowers its sail" <|
            \_ ->
                ( (apply [ RaiseSail ] racing).sailLevel == racing.sailLevel
                , (apply [ LowerSail ] racing).sailLevel == racing.sailLevel
                )
                    |> Expect.equal ( False, False )
        , test "while lost, FireCannons adds no cannonball" <|
            \_ ->
                let
                    lost =
                        apply [ GraphicsLost ] racing
                in
                List.length (apply [ FireCannons, KeyDown "KeyF" ] lost).cannonballs
                    |> Expect.equal (List.length lost.cannonballs)
        , test "while lost, the sail setting does not change" <|
            \_ ->
                let
                    lost =
                        apply [ GraphicsLost ] racing
                in
                [ apply [ RaiseSail ] lost
                , apply [ LowerSail ] lost
                , apply [ KeyDown "KeyQ", KeyDown "ArrowDown" ] lost
                , apply [ KeyDown "KeyE", KeyDown "ArrowUp" ] lost
                , apply [ DropAnchor ] lost
                ]
                    |> List.map .sailLevel
                    |> Expect.equal (List.repeat 5 lost.sailLevel)
        , test "once restored, FireCannons works again" <|
            \_ ->
                let
                    restored =
                        apply [ GraphicsLost, FireCannons, GraphicsRestored ] racing
                in
                List.length (apply [ FireCannons ] restored).cannonballs
                    |> Expect.greaterThan (List.length restored.cannonballs)
        ]
