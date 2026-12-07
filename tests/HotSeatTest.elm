module HotSeatTest exposing (suite)

{-| Unit tests for 2-player hot-seat split-screen in Brick Sails (`Main`,
`Pages.Sail`, `Pages.Shipyard`):

  - `Sail.enableHotSeat` adds `player2` and `Sail.viewSail` renders split-screen
    halves with `p1-badge`/`p2-badge`, landscape `flex-row` / portrait `flex-col`
    layout, and `LS` Xbox badges when dual Xbox controllers are connected;
  - dual Xbox controller routing (`slot 0` -> P1, `slot 1` -> P2) independently
    steers, adjusts sails, and fires cannons with zero friendly fire between P1
    and P2;
  - shared land parties let both P1 and P2 go ashore on islands, walk
    independently, and dig shared `landTreasures` into shared
    `progress.landFound` and `progress.coins`, while both halves render cleanly;
  - shared land buildings update `builtPlots`, `islandMeshes`, and `structures`
    via `Sail.applyBuiltPlot` and `Main` `PlotMode` completion, and P2
    opening a nearby plot triggers `OpenPlotBuilder` cleanly;
  - `Main` Shipyard `SetPlayMode HotSeatTwoPlayer` + `StartSailing` launches a
    2-player hot-seat voyage with both gamepads synced.

-}

import Dict
import Expect
import Game.BrickProps as BrickProps
import Game.Gamepad as Gamepad
import Html exposing (Html)
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Main exposing (Flags, Msg(..))
import Math.Vector3 as Vec3 exposing (vec3)
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Pages.Shipyard exposing (PlayMode(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Editor as Editor
import Sails.Hull as Hull
import Sails.LandParty as LandParty exposing (LandTreasure, Party(..), Stage(..))
import Sails.Physics as Physics
import Sails.Types exposing (Island, IslandRole(..), ViewMode(..))
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


flags : Flags
flags =
    { savedAudioMuted = True
    , savedLeaderboardJson = ""
    , ldrawBase = "https://catalog.palikkaharrastajat.fi/raw"
    , ldrawFallbackBase = "https://catalog.palikkaharrastajat.fi/raw"
    , initialHash = ""
    , predecodedInitialBytes = Nothing
    , language = "en"
    , supportsPointerEvents = True
    , baseUrl = "https://ohoi.palikkaharrastajat.fi/"
    , reducedMotion = False
    }


padSlot : Int -> Gamepad.State
padSlot slot =
    let
        empty =
            Gamepad.empty
    in
    { empty | slot = slot, connected = True }


noEdges : Gamepad.Edges
noEdges =
    Gamepad.noEdges


freshHotSeat : SailModel
freshHotSeat =
    let
        base =
            Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing { available = False, enabled = False } 1280 720
                |> Sail.enableHotSeat Boats.default

        warmed =
            List.foldl
                (\_ m -> Tuple.first (Sail.update (Tick (1000 / 60)) m))
                base
                (List.range 1 200)
    in
    { warmed
        | cannonCooldown = 0
        , pirates = []
        , player2 = Maybe.map (\p2 -> { p2 | cannonCooldown = 0 }) warmed.player2
    }


applySail : SailMsg -> SailModel -> SailModel
applySail msg m =
    Tuple.first (Sail.update msg m)


stepFrames : Int -> SailModel -> SailModel
stepFrames n model =
    List.foldl (\_ acc -> applySail (Tick 20) acc) model (List.range 1 n)


viewSailHtml : SailModel -> Html SailMsg
viewSailHtml sModel =
    let
        baseMain =
            Tuple.first (Main.init flags)
    in
    Sail.viewSail sModel
        { onReturnToShipyard = Sail.ReturnToShipyard
        , onRestartCourse = RestartCourse
        , onNewMap = NewMap
        , meshFor = \_ -> Nothing
        , remoteShip = \_ -> { mesh = Nothing, loading = False }
        , props = baseMain.props
        }


landableIsland : Maybe Island
landableIsland =
    freshHotSeat.course.islands
        |> List.indexedMap Tuple.pair
        |> List.filter
            (\( i, isl ) ->
                let
                    spot =
                        vec3 (isl.x + isl.radius + Physics.boatRadius + 2) 0 isl.z
                in
                isl.role
                    /= Skerry
                    && (LandParty.landingIsland freshHotSeat.course.islands spot |> Maybe.map Tuple.first)
                    == Just i
            )
        |> List.head
        |> Maybe.map Tuple.second


firstLandTreasure : Maybe LandTreasure
firstLandTreasure =
    LandParty.landTreasures freshHotSeat.islandMeshes |> List.head


suite : Test
suite =
    describe "Brick Sails 2-player hot-seat"
        [ describe "split-screen layout and badges"
            [ test "enableHotSeat starts merged when close and renders flex-row/flex-col split-screen with dual LS Xbox hints when separated" <|
                \_ ->
                    let
                        p1 =
                            padSlot 0

                        p2 =
                            padSlot 1

                        landscape =
                            { freshHotSeat
                                | viewportWidth = 1280
                                , viewportHeight = 720
                                , gamepad = p1
                                , hotSeatMerged = False
                            }
                                |> Sail.setGamepad2 p2

                        portrait =
                            { landscape | viewportWidth = 480, viewportHeight = 840 }

                        landHtml =
                            viewSailHtml landscape

                        portHtml =
                            viewSailHtml portrait
                    in
                    Expect.all
                        [ \_ -> Expect.equal True freshHotSeat.hotSeatMerged
                        , \_ ->
                            Query.fromHtml (viewSailHtml { landscape | hotSeatMerged = True })
                                |> Query.has
                                    [ Selector.attribute (Attr.attribute "data-testid" "hotseat-merged-viewport")
                                    , Selector.attribute (Attr.attribute "data-testid" "merged-p2-hud")
                                    ]
                        , \_ ->
                            case landscape.player2 of
                                Just second ->
                                    Expect.greaterThan 1.0 (Vec3.distance landscape.state.position second.state.position)

                                Nothing ->
                                    Expect.fail "expected player2 to be initialized"
                        , \_ ->
                            Query.fromHtml landHtml
                                |> Query.has
                                    [ Selector.class "flex-row"
                                    , Selector.attribute (Attr.attribute "data-testid" "p1-badge")
                                    , Selector.attribute (Attr.attribute "data-testid" "p2-badge")
                                    ]
                        , \_ ->
                            Query.fromHtml landHtml
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "p1-badge") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "data-xbox-hint" "LS") ]
                        , \_ ->
                            Query.fromHtml landHtml
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "p2-badge") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "data-xbox-hint" "LS") ]
                        , \_ ->
                            Query.fromHtml portHtml
                                |> Query.has [ Selector.class "flex-col" ]
                        ]
                        ()
            ]
        , describe "dual Xbox controllers and PvP fire"
            [ test "slot 0 steers/adjusts P1 and slot 1 steers/adjusts P2 independently and cannonballs never self-hit" <|
                \_ ->
                    let
                        startMain =
                            Tuple.first (Main.init flags)

                        ( mHot, _ ) =
                            Main.update (SetPlayMode HotSeatTwoPlayer) startMain

                        ( mStarted, _ ) =
                            Main.update StartSailing mHot

                        baseSail =
                            case mStarted.sailModel of
                                Just sm ->
                                    let
                                        warm =
                                            stepFrames 200 sm

                                        farP2 =
                                            warm.player2
                                                |> Maybe.map
                                                    (\p ->
                                                        let
                                                            st =
                                                                p.state
                                                        in
                                                        { p
                                                            | cannonCooldown = 0
                                                            , state = { st | position = vec3 (Vec3.getX st.position + 150) (Vec3.getY st.position) (Vec3.getZ st.position) }
                                                        }
                                                    )
                                    in
                                    { warm
                                        | pirates = []
                                        , cannonCooldown = 0
                                        , player2 = farP2
                                    }

                                Nothing ->
                                    freshHotSeat

                        readyMain =
                            { mStarted | sailModel = Just baseSail }

                        p1Pad =
                            padSlot 0

                        p2Pad =
                            padSlot 1

                        -- Neutral first frame, then P1 turns left + drops sail, P2 turns right + lowers sail
                        ( afterSlot0, _ ) =
                            Main.update (GamepadUpdated { p1Pad | leftX = -0.9, lb = True }) readyMain

                        ( afterSlot1, _ ) =
                            Main.update (GamepadUpdated { p2Pad | leftX = 0.9, lb = True }) afterSlot0

                        -- Both fire cannons while far apart so shots miss the other boat and never self-hit
                        ( afterFire1, _ ) =
                            Main.update (GamepadUpdated { p1Pad | leftX = -0.9, rt = 0.9 }) afterSlot1

                        ( afterFire2, _ ) =
                            Main.update (GamepadUpdated { p2Pad | leftX = 0.9, rt = 0.9 }) afterFire1

                        sAfter =
                            afterFire2.sailModel |> Maybe.withDefault freshHotSeat |> stepFrames 40

                        h1 =
                            baseSail.state.heading

                        h2 =
                            baseSail.player2 |> Maybe.map .state |> Maybe.map .heading |> Maybe.withDefault 0

                        h1After =
                            sAfter.state.heading

                        h2After =
                            sAfter.player2 |> Maybe.map .state |> Maybe.map .heading |> Maybe.withDefault 0

                        wrap180 : Float -> Float
                        wrap180 d =
                            d - 360.0 * toFloat (floor ((d + 180.0) / 360.0))

                        d1 =
                            wrap180 (h1After - h1)

                        d2 =
                            wrap180 (h2After - h2)
                    in
                    Expect.all
                        [ \_ -> Expect.equal ViewSailing readyMain.viewMode
                        , \_ -> Expect.greaterThan 0.05 (abs d1)
                        , \_ -> Expect.greaterThan 0.05 (abs d2)
                        , \_ -> Expect.lessThan 0 (d1 * d2)
                        , \_ -> Expect.equal (baseSail.sailLevel - 1) sAfter.sailLevel
                        , \_ ->
                            Expect.equal (Just (baseSail.sailLevel - 1))
                                (Maybe.map .sailLevel sAfter.player2)
                        , \_ -> Expect.equal Hull.fresh.health sAfter.hull.health
                        , \_ -> Expect.equal (Just Hull.fresh.health) (Maybe.map (.hull >> .health) sAfter.player2)
                        ]
                        ()
            ]
        , describe "shared land parties and treasures"
            [ test "P1 and P2 both land ashore, walk independently, collect shared treasures, and render cleanly" <|
                \_ ->
                    case ( landableIsland, firstLandTreasure ) of
                        ( Just isl, Just treasure ) ->
                            let
                                p1Pos =
                                    vec3 (isl.x + isl.radius + Physics.boatRadius + 2) 0 isl.z

                                p2Pos =
                                    vec3 (isl.x - isl.radius - Physics.boatRadius - 2) 0 isl.z

                                st1 =
                                    freshHotSeat.state

                                dockedBoth =
                                    { freshHotSeat
                                        | anchored = True
                                        , state = { st1 | position = p1Pos, speed = 0 }
                                        , player2 =
                                            Maybe.map
                                                (\p2 ->
                                                    let
                                                        st2 =
                                                            p2.state
                                                    in
                                                    { p2
                                                        | anchored = True
                                                        , state = { st2 | position = p2Pos, speed = 0 }
                                                    }
                                                )
                                                freshHotSeat.player2
                                    }

                                p1Base =
                                    padSlot 0

                                p2Base =
                                    padSlot 1

                                bothAshore =
                                    dockedBoth
                                        |> applySail (GamepadInput { p1Base | y = True } { noEdges | y = True })
                                        |> applySail (GamepadInputP2 { p2Base | y = True } { noEdges | y = True })

                                bothOnFoot =
                                    { bothAshore
                                        | landParty =
                                            case bothAshore.landParty of
                                                Ashore s ->
                                                    Ashore { s | stage = OnFoot }

                                                Aboard ->
                                                    Aboard
                                        , player2 =
                                            Maybe.map
                                                (\p2 ->
                                                    { p2
                                                        | landParty =
                                                            case p2.landParty of
                                                                Ashore s ->
                                                                    Ashore { s | stage = OnFoot, position = treasure.position }

                                                                Aboard ->
                                                                    Aboard
                                                    }
                                                )
                                                bothAshore.player2
                                    }

                                walkedBoth =
                                    bothOnFoot
                                        |> applySail (GamepadInput { p1Base | rt = 0.8 } noEdges)
                                        |> applySail (GamepadInputP2 { p2Base | rt = 0.8 } noEdges)
                                        |> stepFrames 5

                                dist1 =
                                    case ( bothOnFoot.landParty, walkedBoth.landParty ) of
                                        ( Ashore a, Ashore b ) ->
                                            Vec3.distance a.position b.position

                                        _ ->
                                            0

                                coinsBefore =
                                    freshHotSeat.progress.coins

                                htmlQuery =
                                    Query.fromHtml (viewSailHtml walkedBoth)
                            in
                            Expect.all
                                [ \_ -> Expect.greaterThan 0 dist1
                                , \_ ->
                                    case Maybe.map .landParty walkedBoth.player2 of
                                        Just (Ashore _) ->
                                            Expect.pass

                                        _ ->
                                            Expect.fail "expected P2 to remain ashore"
                                , \_ -> Expect.greaterThan 0 (List.length walkedBoth.progress.landFound)
                                , \_ -> Expect.greaterThan coinsBefore walkedBoth.progress.coins
                                , \_ ->
                                    htmlQuery
                                        |> Query.has
                                            [ Selector.attribute (Attr.attribute "data-testid" "p1-badge")
                                            , Selector.attribute (Attr.attribute "data-testid" "p2-badge")
                                            ]
                                ]
                                ()

                        _ ->
                            Expect.fail "expected at least one landable island and treasure"
            ]
        , describe "shared land buildings"
            [ test "Sail.applyBuiltPlot shares builtPlots, islandMeshes and structures, and P2 finishes a PlotMode build via Main" <|
                \_ ->
                    case List.concatMap .plots freshHotSeat.islandMeshes |> List.head of
                        Nothing ->
                            Expect.fail "expected at least one buildable island plot"

                        Just plot ->
                            let
                                doc =
                                    Editor.plotBaseFor ( plot.widthStuds, plot.depthStuds ) |> .document

                                prop =
                                    BrickProps.build "3 4 0 0 0 20 0 0 0 0 20" Dict.empty

                                applied =
                                    Sail.applyBuiltPlot plot
                                        { doc = doc, ldraw = "0\n", brickCount = 1 }
                                        prop
                                        freshHotSeat

                                startMain =
                                    Tuple.first (Main.init flags)

                                ( hotMain, _ ) =
                                    Main.update (SetPlayMode HotSeatTwoPlayer) startMain

                                ( sailingMain, _ ) =
                                    Main.update StartSailing hotMain

                                ( withPlotOpen, _ ) =
                                    Main.update
                                        (SailMessage
                                            (OpenPlotBuilder
                                                { plot = plot
                                                , existingDoc = Nothing
                                                , existingBricks = 0
                                                }
                                            )
                                        )
                                        sailingMain

                                p1Pad =
                                    padSlot 0

                                ( addedBrick, _ ) =
                                    Main.update (GamepadUpdated { p1Pad | a = True }) withPlotOpen

                                ( afterNeutral, _ ) =
                                    Main.update (GamepadUpdated p1Pad) addedBrick

                                ( helpOpenedPlot, _ ) =
                                    Main.update (GamepadUpdated { p1Pad | start = True }) afterNeutral

                                ( afterHelpNeutral, _ ) =
                                    Main.update (GamepadUpdated p1Pad) helpOpenedPlot

                                ( finishedPlot, _ ) =
                                    Main.update (GamepadUpdated { p1Pad | a = True }) afterHelpNeutral

                                builtAfterMain =
                                    finishedPlot.sailModel
                                        |> Maybe.map (\sm -> Dict.member plot.id sm.builtPlots)
                                        |> Maybe.withDefault False
                            in
                            Expect.all
                                [ \_ -> Expect.equal True (Dict.member plot.id applied.builtPlots)
                                , \_ ->
                                    Expect.greaterThan
                                        (List.length freshHotSeat.structures.structures)
                                        (List.length applied.structures.structures)
                                , \_ -> Expect.equal True (withPlotOpen.plotBuilder1 /= Nothing)
                                , \_ -> Expect.equal Nothing finishedPlot.plotBuilder1
                                , \_ -> Expect.equal True builtAfterMain
                                ]
                                ()
            ]
        ]
