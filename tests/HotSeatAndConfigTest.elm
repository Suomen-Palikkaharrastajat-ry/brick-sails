module HotSeatAndConfigTest exposing (suite)

{-| Unit tests covering:

  - Shipyard Configuration panel (`config-section`) next to World and Crew,
    housing rule-of-fourths camera framing (`fourth-framing-toggle`) and a
    gamepad-gated Fullscreen toggle (`fullscreen-toggle`).
  - Complete removal of `Cutter` and Player 2 ship defaulting to Player 1's
    ship unless customized separately.
  - Hot-seat PvP cannon targeting and hull damage between P1 and P2 in a
    100% shared realtime world.
  - Dynamic hot-seat screen merging/splitting with distance hysteresis, shared
    camera pullback (`CameraRig.stepSharedFollow`), and merged vs split views.
  - Independent split-screen plot building (`plotBuilder1` / `plotBuilder2`)
    while the other player continues sailing live in real time, plus same-plot
    concurrency guard and shared coin budget updates.

-}

import Dict
import Expect
import Game.Gamepad as Gamepad
import Html exposing (Html)
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Main exposing (Flags, Model, Msg(..))
import Math.Vector3 as Vec3 exposing (vec3)
import Pages.Build as Build
import Pages.Sail as Sail exposing (SailMsg(..))
import Pages.Shipyard as Shipyard exposing (PlayMode(..), PlayerSlot(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.CameraRig as CameraRig
import Sails.Chart as Chart
import Sails.Difficulty as Difficulty
import Sails.Hull as Hull
import Sails.I18n as T
import Sails.Pirates as Pirates
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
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


viewShipyardOf : Model -> Html Msg
viewShipyardOf m =
    viewShipyardWithSaved m False


viewShipyardWithSaved : Model -> Bool -> Html Msg
viewShipyardWithSaved m hasSavedGame =
    let
        p2Boat =
            Maybe.withDefault m.boat m.playerTwoBoat
    in
    Shipyard.viewShipyard
        { boat = m.boat
        , mesh = Dict.get m.boat.name m.meshes
        , loading = Nothing
        , loadError = m.loadError
        , course = m.course
        , chart = Chart.fromMap m.course.map
        , time = 0
        , audioMuted = m.audioMuted
        , viewportWidth = m.viewportWidth
        , viewportHeight = m.viewportHeight
        , roomCode = m.roomCodeInput
        , language = m.language
        , hulls = []
        , canEditShip = False
        , selection = m.selection
        , difficulty = Difficulty.default
        , seedText = m.seedText
        , seedEditing = False
        , hasSavedGame = hasSavedGame
        , motionPaused = False
        , helpOpen = False
        , playMode = m.playMode
        , activeSlot = m.activeSlot
        , playerOneName = T.boatName m.language m.boat.name
        , playerTwoName = T.boatName m.language p2Boat.name
        , fourthFraming = m.fourthFraming
        , pvpShooting = m.pvpShooting
        , dynamicSplit = m.dynamicSplit
        , unsinkableHull = m.unsinkableHull
        , freeBuilding = m.freeBuilding
        , musicMuted = m.musicMuted
        , isFullscreen = m.isFullscreen
        , xboxConnected = Gamepad.isConnected m.gamepad
        , xboxFocus = Just m.shipyardFocus
        , actions =
            { onStartSailing = StartSailing
            , onContinueSavedGame = ContinueSavedGame
            , onDeleteSavedGame = DeleteSavedGame
            , onJoinMultiplayer = JoinMultiplayer
            , onRoomCodeChanged = RoomCodeChanged
            , onScanRoomCode = ScanRoomCode
            , onToggleMute = Main.ToggleMute
            , onStartBuild = StartBuild
            , onEditShip = EditShip
            , onPickBiome = PickBiome
            , onPickSeason = PickSeason
            , onPickWeather = PickWeather
            , onPickDifficulty = PickDifficulty
            , onEditSeed = EditSeed
            , onSeedInput = SeedTyped
            , onCommitSeed = CommitSeed
            , onCopyMapLink = CopyMapLink
            , onKeepFocus = NoOp
            , onToggleMotion = ToggleShipyardMotion
            , onToggleHelp = ToggleShipyardHelp
            , onSetPlayMode = SetPlayMode
            , onSelectPlayerSlot = SelectPlayerSlot
            , onToggleFourthFraming = ToggleFourthFraming
            , onTogglePvpShooting = TogglePvpShooting
            , onToggleDynamicSplit = ToggleDynamicSplit
            , onToggleUnsinkableHull = ToggleUnsinkableHull
            , onToggleFreeBuilding = ToggleFreeBuilding
            , onToggleMusic = Main.ToggleMusic
            , onToggleFullscreen = ToggleFullscreen
            }
        }


suite : Test
suite =
    describe "Config panel, ship defaults, PvP, dynamic split screen & independent plot building"
        [ describe "Shipyard Configuration panel & Fullscreen button"
            [ test "renders Config panel with fourth-framing-toggle and shows fullscreen-toggle only when gamepad is connected" <|
                \_ ->
                    let
                        mDisconnected =
                            Tuple.first (Main.init flags)

                        ( mConnected, _ ) =
                            Main.update (GamepadUpdated (padSlot 0)) mDisconnected

                        ( mFullscreen, _ ) =
                            Main.update (FullscreenChanged True) mConnected

                        disconnectedQuery =
                            Query.fromHtml (viewShipyardOf mDisconnected)

                        connectedQuery =
                            Query.fromHtml (viewShipyardOf mConnected)

                        fullscreenQuery =
                            Query.fromHtml (viewShipyardOf mFullscreen)
                    in
                    Expect.all
                        [ \_ ->
                            disconnectedQuery
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "options-row") ]
                                |> Query.has
                                    [ Selector.attribute (Attr.attribute "data-testid" "track-section")
                                    , Selector.attribute (Attr.attribute "data-testid" "crew-section")
                                    , Selector.attribute (Attr.attribute "data-testid" "config-section")
                                    ]
                        , \_ ->
                            disconnectedQuery
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "config-controls-row") ]
                                |> Query.has
                                    [ Selector.attribute (Attr.attribute "data-testid" "fourth-framing-toggle")
                                    , Selector.attribute (Attr.attribute "data-testid" "pvp-shooting-toggle")
                                    , Selector.attribute (Attr.attribute "data-testid" "dynamic-split-toggle")
                                    , Selector.attribute (Attr.attribute "data-testid" "unsinkable-hull-toggle")
                                    , Selector.attribute (Attr.attribute "data-testid" "free-building-toggle")
                                    , Selector.attribute (Attr.attribute "data-testid" "music-toggle")
                                    ]
                        , \_ ->
                            disconnectedQuery
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "pvp-shooting-toggle") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "aria-pressed" "true") ]
                        , \_ ->
                            disconnectedQuery
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "dynamic-split-toggle") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "aria-pressed" "true") ]
                        , \_ ->
                            disconnectedQuery
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "unsinkable-hull-toggle") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "aria-pressed" "false") ]
                        , \_ ->
                            disconnectedQuery
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "free-building-toggle") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "aria-pressed" "false") ]
                        , \_ ->
                            disconnectedQuery
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "music-toggle") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "aria-pressed" "true") ]
                        , \_ ->
                            disconnectedQuery
                                |> Query.findAll [ Selector.attribute (Attr.attribute "data-testid" "fullscreen-toggle") ]
                                |> Query.count (Expect.equal 0)
                        , \_ ->
                            connectedQuery
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "config-controls-row") ]
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "fullscreen-toggle") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "aria-pressed" "false") ]
                        , \_ ->
                            fullscreenQuery
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "fullscreen-toggle") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "aria-pressed" "true") ]
                        ]
                        ()
            ]
        , describe "Cutter removal and Player 2 ship default"
            [ test "Cutter is completely removed and P2 defaults to Player 1's ship" <|
                \_ ->
                    let
                        m0 =
                            Tuple.first (Main.init flags)

                        ( mHot, _ ) =
                            Main.update (SetPlayMode HotSeatTwoPlayer) m0

                        ( mSail, _ ) =
                            Main.update StartSailing mHot
                    in
                    Expect.all
                        [ \_ -> Expect.equal False (List.any (\b -> b.name == "Cutter") Boats.all)
                        , \_ -> Expect.equal 3 (List.length Boats.all)
                        , \_ -> Expect.equal Nothing m0.playerTwoBoat
                        , \_ ->
                            Expect.equal (Just mSail.boat.name)
                                (mSail.sailModel |> Maybe.andThen .player2 |> Maybe.map (.boat >> .name))
                        ]
                        ()
            , test "when P2 customizes a ship in Shipyard it keeps P1's boat untouched" <|
                \_ ->
                    let
                        m0 =
                            Tuple.first (Main.init flags)
                                |> (\m -> Tuple.first (Main.update (SetPlayMode HotSeatTwoPlayer) m))
                                |> (\m -> Tuple.first (Main.update (SelectPlayerSlot SlotPlayer2) m))

                        ( opened, _ ) =
                            Main.update EditShip m0

                        ( finished, _ ) =
                            Main.update (BuildMsg Build.Finish) opened

                        ( sailing, _ ) =
                            Main.update StartSailing finished
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (opened.builder /= Nothing)
                        , \_ -> Expect.notEqual Nothing sailing.playerTwoBoat
                        , \_ ->
                            Expect.equal (Just Boats.playerTwoCustomName)
                                (Maybe.map .name sailing.playerTwoBoat)
                        , \_ -> Expect.equal m0.boat.name sailing.boat.name
                        ]
                        ()
            ]
        , describe "Hot-seat PvP cannon targeting and hull damage"
            [ test "P1 and P2 target each other in range and cannonball hits damage the opponent hull cleanly" <|
                \_ ->
                    let
                        base =
                            Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing { available = False, enabled = False } 1280 720
                                |> Sail.enableHotSeat Boats.default

                        p1State =
                            base.state

                        p2State =
                            base.player2 |> Maybe.map .state |> Maybe.withDefault p1State

                        placed =
                            { base
                                | pirates = []
                                , cannonCooldown = 0
                                , state = { p1State | position = vec3 0 0 0, speed = 0 }
                                , player2 =
                                    Maybe.map
                                        (\p2 ->
                                            { p2
                                                | cannonCooldown = 0
                                                , state = { p2State | position = vec3 20 0 0, speed = 0 }
                                            }
                                        )
                                        base.player2
                            }

                        p1Targets =
                            Sail.cannonTargets placed

                        -- Place P1 cannonball directly onto P2's ship and P2 cannonball onto P1's ship
                        p1BallAtP2 =
                            { id = 101
                            , position = vec3 20 0.5 0
                            , velocity = vec3 0 -1 0
                            , age = 0.2
                            , sourceSlot = 1
                            }

                        p2BallAtP1 =
                            { id = 102
                            , position = vec3 0 0.5 0
                            , velocity = vec3 0 -1 0
                            , age = 0.2
                            , sourceSlot = 2
                            }

                        hitP2Only =
                            Tuple.first (Sail.update (Tick 20) { placed | cannonballs = [ p1BallAtP2 ] })

                        hitP1Only =
                            Tuple.first (Sail.update (Tick 20) { placed | cannonballs = [ p2BallAtP1 ] })
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (List.any (\t -> Vec3.distance t (vec3 20 0 0) < 0.1) p1Targets)
                        , \_ -> Expect.lessThan Hull.fresh.health (hitP2Only.player2 |> Maybe.map (.hull >> .health) |> Maybe.withDefault 999)
                        , \_ -> Expect.within (Expect.Absolute 0.01) Hull.fresh.health hitP2Only.hull.health
                        , \_ -> Expect.lessThan Hull.fresh.health hitP1Only.hull.health
                        , \_ -> Expect.within (Expect.Absolute 0.01) Hull.fresh.health (hitP1Only.player2 |> Maybe.map (.hull >> .health) |> Maybe.withDefault 0)
                        ]
                        ()
            , test "hot-seat auto-targeting selects hostile and peaceful NPCs in range before other player, and targets other player only when no NPCs are in range" <|
                \_ ->
                    let
                        base =
                            Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing { available = False, enabled = False } 1280 720
                                |> Sail.enableHotSeat Boats.default

                        friendlyBase =
                            Sail.setDifficulty Difficulty.FriendlyNpcs base
                    in
                    case ( base.pirates, friendlyBase.traffic ) of
                        ( p :: _, t :: _ ) ->
                            let
                                pRec =
                                    Vec3.toRecord (Pirates.stateAt base.simTime p).position

                                tRec =
                                    Vec3.toRecord (Pirates.stateAt friendlyBase.simTime t).position

                                placeRelative d1 d2 centerRec model =
                                    let
                                        p1Pos =
                                            vec3 (centerRec.x - d1) 0 centerRec.z

                                        p2Pos =
                                            vec3 (centerRec.x - d2) 0 centerRec.z

                                        p1State =
                                            model.state
                                    in
                                    { model
                                        | state = { p1State | position = p1Pos, speed = 0 }
                                        , player2 =
                                            Maybe.map
                                                (\p2 ->
                                                    let
                                                        st =
                                                            p2.state
                                                    in
                                                    { p2 | state = { st | position = p2Pos, speed = 0 } }
                                                )
                                                model.player2
                                    }

                                withPirate =
                                    placeRelative 22 30 pRec { base | pirates = [ p ], traffic = [] }

                                p1PirateTargets =
                                    Sail.cannonTargets withPirate

                                p2PirateTargets =
                                    Sail.cannonTargetsFor 2 (withPirate.player2 |> Maybe.map (.state >> .position) |> Maybe.withDefault (vec3 0 0 0)) withPirate

                                p1ExpectedPirate =
                                    vec3 pRec.x (Vec3.getY (Maybe.withDefault (vec3 0 0 0) (List.head p1PirateTargets))) pRec.z

                                withTraffic =
                                    placeRelative 22 30 tRec { friendlyBase | pirates = [], traffic = [ t ] }

                                p1TrafficTargets =
                                    Sail.cannonTargets withTraffic

                                outOfRangeNpc =
                                    placeRelative 50 65 pRec { base | pirates = [ p ], traffic = [] }

                                p1FallbackTargets =
                                    Sail.cannonTargets outOfRangeNpc

                                p2FallbackTargets =
                                    Sail.cannonTargetsFor 2 (outOfRangeNpc.player2 |> Maybe.map (.state >> .position) |> Maybe.withDefault (vec3 0 0 0)) outOfRangeNpc
                            in
                            Expect.all
                                [ \_ -> Expect.equal True (List.any (\pos -> Vec3.distance pos p1ExpectedPirate < 5.0) p1PirateTargets)
                                , \_ -> Expect.equal False (List.any (\pos -> Vec3.distance pos (vec3 (pRec.x - 30) 0 pRec.z) < 5.0) p1PirateTargets)
                                , \_ -> Expect.equal True (List.any (\pos -> Vec3.distance pos p1ExpectedPirate < 5.0) p2PirateTargets)
                                , \_ -> Expect.equal False (List.any (\pos -> Vec3.distance pos (vec3 (pRec.x - 22) 0 pRec.z) < 5.0) p2PirateTargets)
                                , \_ -> Expect.equal True (List.any (\pos -> Vec3.distance pos (vec3 tRec.x (Vec3.getY pos) tRec.z) < 5.0) p1TrafficTargets)
                                , \_ -> Expect.equal False (List.any (\pos -> Vec3.distance pos (vec3 (tRec.x - 30) 0 tRec.z) < 5.0) p1TrafficTargets)
                                , \_ -> Expect.equal True (List.any (\pos -> Vec3.distance pos (vec3 (pRec.x - 65) 0 pRec.z) < 1.0) p1FallbackTargets)
                                , \_ -> Expect.equal True (List.any (\pos -> Vec3.distance pos (vec3 (pRec.x - 50) 0 pRec.z) < 1.0) p2FallbackTargets)
                                ]
                                ()

                        _ ->
                            Expect.fail "expected at least one pirate and one peaceful traffic ship"
            , test "pvpShooting setting toggles in Shipyard Config, prevents player targeting & hits when off, while pirate shots still hit" <|
                \_ ->
                    let
                        m0 =
                            Tuple.first (Main.init flags)

                        ( mPvpOff, _ ) =
                            Main.update TogglePvpShooting m0

                        ( mSailing, _ ) =
                            Main.update StartSailing mPvpOff

                        baseOff =
                            Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing { available = False, enabled = False } 1280 720
                                |> Sail.enableHotSeat Boats.default
                                |> Sail.setPvpShooting False

                        p1State =
                            baseOff.state

                        p2State =
                            baseOff.player2 |> Maybe.map .state |> Maybe.withDefault p1State

                        placedOff =
                            { baseOff
                                | pirates = []
                                , traffic = []
                                , state = { p1State | position = vec3 0 0 0, speed = 0 }
                                , player2 =
                                    Maybe.map
                                        (\p2 ->
                                            { p2 | state = { p2State | position = vec3 20 0 0, speed = 0 } }
                                        )
                                        baseOff.player2
                            }

                        p1BallAtP2 =
                            { id = 201
                            , position = vec3 20 0.5 0
                            , velocity = vec3 0 -1 0
                            , age = 0.2
                            , sourceSlot = 1
                            }

                        p2BallAtP1 =
                            { id = 202
                            , position = vec3 0 0.5 0
                            , velocity = vec3 0 -1 0
                            , age = 0.2
                            , sourceSlot = 2
                            }

                        pirateBallAtP1 =
                            { id = 203
                            , position = vec3 0 0.5 0
                            , velocity = vec3 0 -1 0
                            , age = 0.2
                            , sourceSlot = Pirates.shipSlot 0
                            }

                        afterPlayerBalls =
                            Tuple.first (Sail.update (Tick 20) { placedOff | cannonballs = [ p1BallAtP2, p2BallAtP1 ] })

                        afterPirateBall =
                            Tuple.first (Sail.update (Tick 20) { placedOff | cannonballs = [ pirateBallAtP1 ] })
                    in
                    Expect.all
                        [ \_ -> Expect.equal True m0.pvpShooting
                        , \_ -> Expect.equal False mPvpOff.pvpShooting
                        , \_ ->
                            Query.fromHtml (viewShipyardOf mPvpOff)
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "pvp-shooting-toggle") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "aria-pressed" "false") ]
                        , \_ -> Expect.equal (Just False) (Maybe.map .pvpShooting mSailing.sailModel)
                        , \_ -> Expect.equal False (List.any (\t -> Vec3.distance t (vec3 20 0 0) < 0.1) (Sail.cannonTargets placedOff))
                        , \_ -> Expect.equal False (List.any (\t -> Vec3.distance t (vec3 0 0 0) < 0.1) (Sail.cannonTargetsFor 2 (vec3 20 0 0) placedOff))
                        , \_ -> Expect.within (Expect.Absolute 0.01) Hull.fresh.health afterPlayerBalls.hull.health
                        , \_ -> Expect.within (Expect.Absolute 0.01) Hull.fresh.health (afterPlayerBalls.player2 |> Maybe.map (.hull >> .health) |> Maybe.withDefault 0)
                        , \_ -> Expect.lessThan Hull.fresh.health afterPirateBall.hull.health
                        ]
                        ()
            ]
        , describe "Dynamic hot-seat screen merge / split & shared camera"
            [ test "hysteresis merges <= 35 m, splits >= 52 m, and forces split when builder or trade modal is open" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal True (Sail.nextHotSeatMerged { currentlyMerged = False, forceSplit = False, separation = 30.0 })
                        , \_ -> Expect.equal False (Sail.nextHotSeatMerged { currentlyMerged = False, forceSplit = False, separation = 42.0 })
                        , \_ -> Expect.equal True (Sail.nextHotSeatMerged { currentlyMerged = True, forceSplit = False, separation = 42.0 })
                        , \_ -> Expect.equal False (Sail.nextHotSeatMerged { currentlyMerged = True, forceSplit = False, separation = 55.0 })
                        , \_ -> Expect.equal False (Sail.nextHotSeatMerged { currentlyMerged = True, forceSplit = True, separation = 10.0 })
                        ]
                        ()
            , test "CameraRig.stepSharedFollow centers on midpoint and pulls back smoothly as players separate" <|
                \_ ->
                    let
                        initCam =
                            CameraRig.initFollow (vec3 0 0 0) 0

                        closeCam =
                            List.foldl
                                (\_ c -> CameraRig.stepSharedFollow 0.05 (16 / 9) (vec3 0 0 0) 0 (vec3 8 0 0) 0 c)
                                initCam
                                (List.range 1 40)

                        wideCam =
                            List.foldl
                                (\_ c -> CameraRig.stepSharedFollow 0.05 (16 / 9) (vec3 0 0 0) 0 (vec3 48 0 0) 0 c)
                                initCam
                                (List.range 1 40)
                    in
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 1.0) 24.0 (Vec3.getX wideCam.focus)
                        , \_ -> Expect.greaterThan (closeCam.distance + 10.0) wideCam.distance
                        ]
                        ()
            , test "Tick transitions between merged and split screen automatically based on distance" <|
                \_ ->
                    let
                        hot =
                            Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing { available = False, enabled = False } 1280 720
                                |> Sail.enableHotSeat Boats.default

                        p1 =
                            hot.state

                        p2 =
                            hot.player2 |> Maybe.map .state |> Maybe.withDefault p1

                        movedApart =
                            { hot
                                | pirates = []
                                , state = { p1 | position = vec3 0 0 0, speed = 0 }
                                , player2 = Maybe.map (\second -> { second | state = { p2 | position = vec3 80 0 0, speed = 0 } }) hot.player2
                            }
                                |> (\m -> Tuple.first (Sail.update (Tick 20) m))

                        movedBackClose =
                            { movedApart
                                | player2 = Maybe.map (\second -> { second | state = { p2 | position = vec3 12 0 0, speed = 0 } }) movedApart.player2
                            }
                                |> (\m -> Tuple.first (Sail.update (Tick 20) m))
                    in
                    Expect.all
                        [ \_ -> Expect.equal True hot.hotSeatMerged
                        , \_ -> Expect.equal False movedApart.hotSeatMerged
                        , \_ -> Expect.equal True movedBackClose.hotSeatMerged
                        ]
                        ()
            ]
        , describe "Independent split-screen plot building"
            [ test "P1 and P2 can build different plots simultaneously on their own halves while sailing advances and same-plot collisions are blocked" <|
                \_ ->
                    let
                        m0 =
                            Tuple.first (Main.init flags)
                                |> (\m -> Tuple.first (Main.update (SetPlayMode HotSeatTwoPlayer) m))
                                |> (\m -> Tuple.first (Main.update StartSailing m))
                    in
                    case m0.sailModel of
                        Nothing ->
                            Expect.fail "expected sailModel"

                        Just s0 ->
                            case List.concatMap .plots s0.islandMeshes of
                                plotA :: plotB :: _ ->
                                    let
                                        withCoins =
                                            let
                                                prog =
                                                    s0.progress
                                            in
                                            { m0 | sailModel = Just { s0 | progress = { prog | coins = 40 }, pirates = [] } }

                                        -- P1 opens plotA -> split screen opens P1's builder while P2 keeps sailing
                                        ( p1Open, _ ) =
                                            Main.update
                                                (SailMessage
                                                    (OpenPlotBuilder
                                                        { plot = plotA
                                                        , existingDoc = Nothing
                                                        , existingBricks = 0
                                                        }
                                                    )
                                                )
                                                withCoins

                                        p2PosBefore =
                                            p1Open.sailModel
                                                |> Maybe.andThen .player2
                                                |> Maybe.map (.state >> .position)
                                                |> Maybe.withDefault (vec3 0 0 0)

                                        -- Stepping Sail Tick while P1 builds still advances P2
                                        ( afterTick, _ ) =
                                            Main.update (SailMessage (Tick 20)) p1Open

                                        p2PosAfter =
                                            afterTick.sailModel
                                                |> Maybe.andThen .player2
                                                |> Maybe.map (.state >> .position)
                                                |> Maybe.withDefault (vec3 0 0 0)

                                        -- P2 trying to open the SAME plotA is blocked
                                        ( p2Blocked, _ ) =
                                            Main.update
                                                (SailMessage
                                                    (OpenPlotBuilderP2
                                                        { plot = plotA
                                                        , existingDoc = Nothing
                                                        , existingBricks = 0
                                                        }
                                                    )
                                                )
                                                afterTick

                                        -- P2 opening plotB succeeds independently alongside P1's plotA builder
                                        ( bothOpen, _ ) =
                                            Main.update
                                                (SailMessage
                                                    (OpenPlotBuilderP2
                                                        { plot = plotB
                                                        , existingDoc = Nothing
                                                        , existingBricks = 0
                                                        }
                                                    )
                                                )
                                                p2Blocked

                                        renderedHtml =
                                            Main.view bothOpen

                                        -- P1 adds a brick and finishes -> plotA built, shared coins updated, P2's builder stays open
                                        ( p1Added, _ ) =
                                            Main.update (PlotBuildMsg1 (Build.AddPart "3001.dat")) bothOpen

                                        ( p1Finished, _ ) =
                                            Main.update (PlotBuildMsg1 Build.Finish) p1Added

                                        p2CoinsAfterP1Finish =
                                            p1Finished.plotBuilder2
                                                |> Maybe.andThen
                                                    (\b ->
                                                        case b.mode of
                                                            Build.PlotMode cfg ->
                                                                Just cfg.budgetCoins

                                                            _ ->
                                                                Nothing
                                                    )
                                    in
                                    Expect.all
                                        [ \_ -> Expect.equal True (p1Open.plotBuilder1 /= Nothing)
                                        , \_ -> Expect.equal Nothing p1Open.builder
                                        , \_ -> Expect.equal (Just False) (Maybe.map .hotSeatMerged p1Open.sailModel)
                                        , \_ -> Expect.greaterThan 0.01 (Vec3.distance p2PosBefore p2PosAfter)
                                        , \_ -> Expect.equal Nothing p2Blocked.plotBuilder2
                                        , \_ -> Expect.equal True (bothOpen.plotBuilder2 /= Nothing)
                                        , \_ ->
                                            Query.fromHtml renderedHtml
                                                |> Query.has
                                                    [ Selector.attribute (Attr.attribute "data-testid" "p1-plot-builder-half")
                                                    , Selector.attribute (Attr.attribute "data-testid" "p2-plot-builder-half")
                                                    ]
                                        , \_ -> Expect.equal Nothing p1Finished.plotBuilder1
                                        , \_ -> Expect.equal True (p1Finished.plotBuilder2 /= Nothing)
                                        , \_ -> Expect.equal (Just True) (Maybe.map (\sm -> Dict.member plotA.id sm.builtPlots) p1Finished.sailModel)
                                        , \_ -> Expect.equal (Just 39) (Maybe.map (.progress >> .coins) p1Finished.sailModel)
                                        , \_ -> Expect.equal (Just 39) p2CoinsAfterP1Finish
                                        ]
                                        ()

                                _ ->
                                    Expect.fail "expected at least two buildable island plots"
            ]
        , describe "Crew panel mode toggles, visual preview, and join row layout"
            [ test "renders all four Crew mode toggles without a trailing pipe and puts join row on its own row below the visual" <|
                \_ ->
                    let
                        m0 =
                            Tuple.first (Main.init flags)

                        ( mOnline2, _ ) =
                            Main.update (SetPlayMode OnlineTwoPlayer) m0

                        ( mOnline8, _ ) =
                            Main.update (SetPlayMode OnlineGridSession) m0

                        q0 =
                            Query.fromHtml (viewShipyardOf m0)

                        q2 =
                            Query.fromHtml (viewShipyardOf mOnline2)

                        q8 =
                            Query.fromHtml (viewShipyardOf mOnline8)
                    in
                    Expect.all
                        [ \_ ->
                            q0
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "crew-controls-row") ]
                                |> Query.has
                                    [ Selector.attribute (Attr.attribute "data-testid" "mode-solo")
                                    , Selector.attribute (Attr.attribute "data-testid" "mode-hotseat")
                                    , Selector.attribute (Attr.attribute "data-testid" "mode-online-2p")
                                    , Selector.attribute (Attr.attribute "data-testid" "mode-online-8p")
                                    ]
                        , \_ ->
                            q0
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "crew-controls-row") ]
                                |> Query.findAll [ Selector.attribute (Attr.attribute "data-testid" "crew-join-row") ]
                                |> Query.count (Expect.equal 0)
                        , \_ ->
                            q0
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "crew-section") ]
                                |> Query.has
                                    [ Selector.attribute (Attr.attribute "data-testid" "crew-mode-visual")
                                    , Selector.attribute (Attr.attribute "data-testid" "crew-join-row")
                                    ]
                        , \_ ->
                            -- No trailing pipe divider inside crew-controls-row: only 1 divider between local and network modes
                            q0
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "crew-controls-row") ]
                                |> Query.findAll [ Selector.class "w-px" ]
                                |> Query.count (Expect.equal 1)
                        , \_ ->
                            q2
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "mode-online-2p") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "aria-pressed" "true") ]
                        , \_ ->
                            q2
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "crew-mode-visual") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "data-mode" "online-2p") ]
                        , \_ ->
                            q8
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "mode-online-8p") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "aria-pressed" "true") ]
                        , \_ ->
                            q8
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "crew-mode-visual") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "data-mode" "online-8p") ]
                        ]
                        ()
            , test "network Crew options toggle mode without starting, and sail-action-button starts hosting even when a saved game exists" <|
                \_ ->
                    let
                        m0 =
                            Tuple.first (Main.init flags)

                        ( mOnline2, selectCmd ) =
                            Main.update (SetPlayMode OnlineTwoPlayer) m0

                        ( mHosted2, hostCmd2 ) =
                            Main.update StartSailing mOnline2

                        ( mOnline8, _ ) =
                            Main.update (SetPlayMode OnlineGridSession) m0

                        ( mHosted8, hostCmd8 ) =
                            Main.update StartSailing mOnline8
                    in
                    Expect.all
                        [ \_ -> Expect.equal m0.viewMode mOnline2.viewMode
                        , \_ -> Expect.equal Cmd.none selectCmd
                        , \_ ->
                            Query.fromHtml (viewShipyardWithSaved mOnline2 True)
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "mode-online-2p") ]
                                |> Event.simulate Event.click
                                |> Event.expect (SetPlayMode OnlineTwoPlayer)
                        , \_ ->
                            Query.fromHtml (viewShipyardWithSaved mOnline2 True)
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "sail-action-button") ]
                                |> Event.simulate Event.click
                                |> Event.expect StartSailing
                        , \_ -> Expect.equal m0.viewMode mHosted2.viewMode
                        , \_ -> Expect.notEqual Cmd.none hostCmd2
                        , \_ -> Expect.equal m0.viewMode mHosted8.viewMode
                        , \_ -> Expect.notEqual Cmd.none hostCmd8
                        ]
                        ()
            ]
        , describe "Dynamic vs always split, Unsinkable Hull, Free Island Building & Music toggles"
            [ test "disabling dynamicSplit keeps 2-player hot-seat side-by-side split even at close proximity" <|
                \_ ->
                    let
                        m0 =
                            Tuple.first (Main.init flags)
                                |> (\m -> Tuple.first (Main.update ToggleDynamicSplit m))
                                |> (\m -> Tuple.first (Main.update (SetPlayMode HotSeatTwoPlayer) m))
                                |> (\m -> Tuple.first (Main.update StartSailing m))

                        afterStep =
                            Main.update (SailMessage (Tick 20)) m0 |> Tuple.first

                        qShell =
                            Query.fromHtml (Main.view afterStep)
                    in
                    Expect.all
                        [ \_ -> Expect.equal False m0.dynamicSplit
                        , \_ -> Expect.equal (Just False) (Maybe.map .hotSeatMerged m0.sailModel)
                        , \_ -> Expect.equal (Just False) (Maybe.map .hotSeatMerged afterStep.sailModel)
                        , \_ -> qShell |> Query.has [ Selector.attribute (Attr.attribute "data-testid" "hotseat-split-viewports") ]
                        ]
                        ()
            , test "Unsinkable Hull keeps both P1 and P2 afloat despite repeated fatal cannonball hits" <|
                \_ ->
                    let
                        base =
                            Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing { available = False, enabled = False } 1280 720
                                |> Sail.enableHotSeat Boats.default
                                |> Sail.setUnsinkableHull True

                        p1State =
                            base.state

                        p2State =
                            base.player2 |> Maybe.map .state |> Maybe.withDefault p1State

                        placed =
                            { base
                                | pirates = []
                                , state = { p1State | position = vec3 0 0 0, speed = 0 }
                                , player2 =
                                    Maybe.map
                                        (\p2 -> { p2 | state = { p2State | position = vec3 20 0 0, speed = 0 } })
                                        base.player2
                            }

                        fatalVolley m =
                            let
                                p1Hit =
                                    { id = 301, position = vec3 0 0.5 0, velocity = vec3 0 -1 0, age = 0.2, sourceSlot = Pirates.shipSlot 0 }

                                p2Hit =
                                    { id = 302, position = vec3 20 0.5 0, velocity = vec3 0 -1 0, age = 0.2, sourceSlot = Pirates.shipSlot 1 }
                            in
                            Tuple.first (Sail.update (Tick 20) { m | cannonballs = [ p1Hit, p2Hit ] })

                        afterManyHits =
                            List.foldl (\_ acc -> fatalVolley acc) placed (List.range 1 12)
                    in
                    Expect.all
                        [ \_ -> Expect.equal False (Hull.wrecked afterManyHits.hull)
                        , \_ -> Expect.atLeast 10.0 afterManyHits.hull.health
                        , \_ -> Expect.equal (Just False) (Maybe.map (.hull >> Hull.wrecked) afterManyHits.player2)
                        , \_ -> Expect.atLeast 10.0 (afterManyHits.player2 |> Maybe.map (.hull >> .health) |> Maybe.withDefault 0)
                        ]
                        ()
            , test "Free Island Building lets a player build on a plot with 0 coins and finishes without spending coins" <|
                \_ ->
                    let
                        m0 =
                            Tuple.first (Main.init flags)
                                |> (\m -> Tuple.first (Main.update ToggleFreeBuilding m))
                                |> (\m -> Tuple.first (Main.update StartSailing m))
                    in
                    case m0.sailModel of
                        Nothing ->
                            Expect.fail "expected sailModel"

                        Just s0 ->
                            case List.concatMap .plots s0.islandMeshes of
                                plotA :: _ ->
                                    let
                                        prog =
                                            s0.progress

                                        zeroCoinsModel =
                                            { m0 | sailModel = Just { s0 | progress = { prog | coins = 0 }, pirates = [] } }

                                        ( opened, _ ) =
                                            Main.update
                                                (SailMessage
                                                    (OpenPlotBuilder
                                                        { plot = plotA
                                                        , existingDoc = Nothing
                                                        , existingBricks = 0
                                                        }
                                                    )
                                                )
                                                zeroCoinsModel

                                        ( added, _ ) =
                                            Main.update (BuildMsg (Build.AddPart "3001.dat")) opened

                                        badgeHasFree =
                                            Query.fromHtml (Main.view added)
                                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "plot-coins-badge") ]
                                                |> Query.has [ Selector.text (T.freeBuildingLabel En) ]

                                        ( finished, _ ) =
                                            Main.update (BuildMsg Build.Finish) added
                                    in
                                    Expect.all
                                        [ \_ -> Expect.equal True m0.freeBuilding
                                        , \_ -> Expect.equal True (opened.builder /= Nothing)
                                        , \_ -> Expect.equal (Just 1) (Maybe.map Build.netCost added.builder)
                                        , \_ -> badgeHasFree
                                        , \_ -> Expect.equal Nothing finished.builder
                                        , \_ -> Expect.equal (Just True) (Maybe.map (\sm -> Dict.member plotA.id sm.builtPlots) finished.sailModel)
                                        , \_ -> Expect.equal (Just 0) (Maybe.map (.progress >> .coins) finished.sailModel)
                                        ]
                                        ()

                                _ ->
                                    Expect.fail "expected at least one buildable island plot"
            , test "Sea Shanty Music toggle updates musicMuted and music-toggle aria-pressed in Settings" <|
                \_ ->
                    let
                        m0 =
                            Tuple.first (Main.init flags)

                        ( mMuted, _ ) =
                            Main.update Main.ToggleMusic m0
                    in
                    Expect.all
                        [ \_ -> Expect.equal False m0.musicMuted
                        , \_ -> Expect.equal True mMuted.musicMuted
                        , \_ ->
                            Query.fromHtml (viewShipyardOf mMuted)
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "music-toggle") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "aria-pressed" "false") ]
                        ]
                        ()
            ]
        ]
