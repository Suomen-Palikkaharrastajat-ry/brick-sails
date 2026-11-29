module LandEdgeTest exposing (suite)

{-| The land party's edge cases on the voyage page (`Pages.Sail`): a wreck
while ashore, a restart (`RestartCourse` and the R key) and a room's
countdown while ashore, a room's telemetry while ashore (the party is local
only: the room still gets the anchored ship), lost graphics while ashore
(and a canvas retry), a new voyage, the anchor, and a second landing in one
visit. Whatever ends
the run puts the party aboard with nothing of the landing left behind.
-}

import Dict
import Expect
import Game.Multiplayer as Multiplayer exposing (Role(..), RoomState)
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Math.Vector3 exposing (Vec3, vec3)
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.HUD exposing (Side(..))
import Sails.LandParty as LandParty exposing (LandTreasure, Party(..), Stage(..))
import Sails.Physics as Physics
import Sails.Types exposing (Island, IslandRole(..))
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


fresh : SailModel
fresh =
    Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing Nothing { available = False, enabled = False } 800 600


besideIsland : Island -> Vec3
besideIsland isl =
    vec3 (isl.x + isl.radius + Physics.boatRadius + 2) 0 isl.z


landable : ( Int, Island )
landable =
    fresh.course.islands
        |> List.indexedMap Tuple.pair
        |> List.filter
            (\( i, isl ) ->
                isl.role
                    /= Skerry
                    && (LandParty.landingIsland fresh.course.islands (besideIsland isl) |> Maybe.map Tuple.first)
                    == Just i
            )
        |> List.head
        |> Maybe.withDefault ( 0, { x = 0, z = 0, radius = 1, height = 1, role = HarbourIsle } )


island : Island
island =
    Tuple.second landable


anchoredBeside : SailModel
anchoredBeside =
    let
        state =
            fresh.state
    in
    { fresh
        | state = { state | position = besideIsland island, speed = 0 }
        , anchored = True
        , cannonCooldown = 0
    }


apply : List SailMsg -> SailModel -> SailModel
apply msgs m =
    List.foldl (\msg x -> Tuple.first (Sail.update msg x)) m msgs


{-| `s` seconds of 20 ms frames.
-}
seconds : Float -> List SailMsg
seconds s =
    List.repeat (round (s * 50)) (Tick 20)


landing : SailModel
landing =
    apply [ LandParty ] anchoredBeside


onFoot : SailModel
onFoot =
    apply (seconds 1.6) landing


{-| On foot with the walk key, the Walk button and a steering button held.
-}
walking : SailModel
walking =
    apply (KeyDown "KeyW" :: Walk True :: Steer Left True :: seconds 0.5) onFoot


returning : SailModel
returning =
    apply (ReturnToShip :: seconds 0.3) (apply (seconds 1) walking |> apply [ KeyUp "KeyW", Walk False, Steer Left False ])


backAboard : SailModel
backAboard =
    apply (seconds 20) returning


shoreOf : SailModel -> Maybe LandParty.Shore
shoreOf m =
    case m.landParty of
        Ashore shore ->
            Just shore

        Aboard ->
            Nothing


wreck : SailModel -> SailModel
wreck m =
    let
        hull =
            m.hull
    in
    { m | hull = { hull | health = 0 } }


firstX : LandTreasure
firstX =
    fresh.landTreasures
        |> List.head
        |> Maybe.withDefault { id = -1, island = -1, position = vec3 0 0 0 }


{-| The party on foot on the first X, which the next frame digs up.
-}
onX : SailModel
onX =
    { fresh
        | anchored = True
        , landParty =
            Ashore
                { island = firstX.island
                , stage = OnFoot
                , position = firstX.position
                , heading = 0
                , speed = 0
                , landingSpot = firstX.position
                , sinceLanded = 10
                , landFrom = firstX.position
                , returnTo = firstX.position
                }
    }


view : SailModel -> Query.Single SailMsg
view m =
    Sail.viewSail m
        { onReturnToShipyard = ReturnToShipyard
        , onRestartCourse = RestartCourse
        , onNewMap = NewMap
        , meshFor = \_ -> Nothing
        , remoteShip = \_ -> { mesh = Nothing, loading = False }
        , props = Dict.empty
        }
        |> Query.fromHtml


testId : String -> Selector.Selector
testId id =
    Selector.attribute (Attr.attribute "data-testid" id)


{-| The landing state of a model that must be a clean new run.
-}
landingState : SailModel -> { party : Party, walk : ( Bool, Bool, Bool ), steer : ( Bool, Bool ), found : List Int, treasures : List LandTreasure, anchored : Bool }
landingState m =
    { party = m.landParty
    , walk = ( m.keyWalkForward, m.keyWalkBack, m.touchWalk )
    , steer = ( m.touchLeft, m.touchRight )
    , found = m.progress.landFound
    , treasures = m.landTreasures
    , anchored = m.anchored
    }


clean : { party : Party, walk : ( Bool, Bool, Bool ), steer : ( Bool, Bool ), found : List Int, treasures : List LandTreasure, anchored : Bool }
clean =
    { party = Aboard
    , walk = ( False, False, False )
    , steer = ( False, False )
    , found = []
    , treasures = LandParty.landTreasures fresh.islandMeshes
    , anchored = False
    }


room : Multiplayer.RoomStatus -> RoomState
room status =
    { roomId = "CREW42"
    , courseId = "island-loop"
    , role = HostCommentator
    , mySlot = 1
    , status = status
    , countdown = 0
    , players = []
    , maxPlayers = 4
    , events = []
    }


{-| The cases ashore: still walking up from the boat, on foot with the walk
held, and walking back.
-}
ashoreCases : List ( String, SailModel )
ashoreCases =
    [ ( "landing", landing ), ( "on foot, walking", walking ), ( "returning", returning ) ]


suite : Test
suite =
    describe "Land party edge cases"
        [ test "the cases start ashore: landing, on foot with the walk held, returning" <|
            \_ ->
                ( List.map (\( _, m ) -> Maybe.map .stage (shoreOf m)) ashoreCases, ( walking.keyWalkForward, walking.touchWalk, walking.touchLeft ) )
                    |> Expect.equal ( [ Just Landing, Just OnFoot, Just Returning ], ( True, True, True ) )
        , describe "Wrecked while ashore"
            (List.concatMap
                (\( name, m ) ->
                    [ test ("the party " ++ name ++ " is aboard on the wreck's own frame, the Walk and steering buttons let go") <|
                        \_ ->
                            let
                                wrecked =
                                    apply [ Tick 20 ] (wreck m)
                            in
                            ( wrecked.landParty, wrecked.touchWalk, ( wrecked.touchLeft, wrecked.touchRight ) )
                                |> Expect.equal ( Aboard, False, ( False, False ) )
                    , test ("the party " ++ name ++ " stays aboard after the wreck, the walk key doing nothing") <|
                        \_ ->
                            (apply (KeyDown "KeyW" :: seconds 2) (apply [ Tick 20 ] (wreck m))).landParty
                                |> Expect.equal Aboard
                    , test ("the wreck screen shows for the party " ++ name) <|
                        \_ -> view (apply [ Tick 20 ] (wreck m)) |> Query.has [ testId "wrecked" ]
                    ]
                )
                ashoreCases
                ++ [ test "the land treasure dug up before the wreck stays counted" <|
                        \_ ->
                            let
                                dug =
                                    apply [ Tick 20 ] onX

                                wrecked =
                                    apply (seconds 1) (wreck dug)
                            in
                            ( wrecked.landParty, wrecked.progress.landFound, wrecked.progress.coins )
                                |> Expect.equal ( Aboard, [ firstX.id ], dug.progress.coins )
                   , test "a held walk key is let go by its key-up once aboard" <|
                        \_ ->
                            (apply [ Tick 20, KeyUp "KeyW" ] (wreck walking)).keyWalkForward |> Expect.equal False
                   ]
            )
        , describe "Restart while ashore"
            (List.concatMap
                (\( name, m ) ->
                    [ test ("RestartCourse with the party " ++ name ++ " starts clean") <|
                        \_ -> landingState (apply [ RestartCourse ] m) |> Expect.equal clean
                    , test ("the R key with the party " ++ name ++ " starts clean") <|
                        \_ -> landingState (apply [ KeyDown "KeyR" ] m) |> Expect.equal clean
                    ]
                )
                ashoreCases
                ++ [ test "a restart after digging up an X ashore forgets it and puts the X back" <|
                        \_ ->
                            let
                                dug =
                                    apply [ Tick 20 ] onX

                                restarted =
                                    apply [ RestartCourse ] dug
                            in
                            -- The X is really dug up before the restart, so the
                            -- empty list after it is the restart's doing.
                            ( dug.progress.landFound, ( restarted.landParty, restarted.progress.landFound, List.member firstX restarted.landTreasures ) )
                                |> Expect.equal ( [ firstX.id ], ( Aboard, [], True ) )
                   , test "the new run's walk keys do not walk anyone: the party is aboard" <|
                        \_ -> (apply (KeyDown "KeyW" :: seconds 1) (apply [ RestartCourse ] walking)).landParty |> Expect.equal Aboard
                   ]
            )
        , describe "Room countdown while ashore"
            (List.map
                (\( name, m ) ->
                    test ("the host's start with the party " ++ name ++ " starts clean") <|
                        \_ ->
                            let
                                inRoom =
                                    { m | multiplayer = Just (room Multiplayer.InRace) }

                                started =
                                    apply [ UpdateMultiplayerRoom (room (Multiplayer.Countdown 3)) ] inRoom
                            in
                            ( landingState started, Sail.waitingForRoom started ) |> Expect.equal ( clean, True )
                )
                ashoreCases
            )
        , describe "In a room while ashore"
            [ test "the telemetry still sends the anchored ship, in the same shape, never the party" <|
                \_ ->
                    let
                        inRoom =
                            { onFoot | multiplayer = Just (room Multiplayer.InRace) }

                        walked =
                            apply (KeyDown "KeyW" :: seconds 2) inRoom

                        sent =
                            Sail.multiplayerTelemetry walked.state walked.progress

                        before =
                            Sail.multiplayerTelemetry inRoom.state inRoom.progress

                        ship =
                            Math.Vector3.toRecord walked.state.position

                        party =
                            Maybe.map (.position >> Math.Vector3.toRecord) (shoreOf walked)

                        xz t =
                            List.take 1 t.pos ++ List.drop 2 t.pos
                    in
                    Expect.all
                        [ \_ -> Maybe.map .stage (shoreOf walked) |> Expect.equal (Just OnFoot)
                        , \_ -> Expect.notEqual (Maybe.map .position (shoreOf walked)) (Maybe.map .position (shoreOf inRoom))
                        , \_ -> ( walked.anchored, walked.state.speed ) |> Expect.equal ( True, 0 )
                        , \_ -> ( List.length sent.pos, List.length sent.rot ) |> Expect.equal ( 3, 3 )
                        , \_ -> xz sent |> Expect.equal [ ship.x, ship.z ]
                        , \_ -> xz sent |> Expect.equal (xz before)
                        , \_ -> Maybe.map (\q -> [ q.x, q.z ]) party |> Expect.notEqual (Just (xz sent))
                        , \_ -> ( sent.speed, sent.progress, sent.finished ) |> Expect.equal ( before.speed, before.progress, before.finished )
                        ]
                        ()
            ]
        , describe "Lost graphics while ashore"
            [ test "the walk stands still while lost and goes on from there after the restore" <|
                \_ ->
                    let
                        lost =
                            apply [ GraphicsLost ] walking

                        waited =
                            apply (seconds 3) lost

                        restored =
                            apply (GraphicsRestored :: KeyDown "KeyW" :: seconds 0.5) waited
                    in
                    Expect.all
                        [ \_ -> waited.landParty |> Expect.equal walking.landParty
                        , \_ -> ( lost.keyWalkForward, lost.touchWalk, lost.touchLeft ) |> Expect.equal ( False, False, False )
                        , \_ -> Maybe.map .stage (shoreOf restored) |> Expect.equal (Just OnFoot)
                        , \_ -> Expect.notEqual (Maybe.map .position (shoreOf restored)) (Maybe.map .position (shoreOf walking))
                        ]
                        ()
            , test "the walk keys wait while lost" <|
                \_ -> (apply [ GraphicsLost, KeyDown "KeyW", KeyDown "KeyS" ] walking |> (\m -> ( m.keyWalkForward, m.keyWalkBack ))) |> Expect.equal ( False, False )
            , test "a canvas retry keeps the party where it was, ashore" <|
                \_ ->
                    let
                        retried =
                            apply (GraphicsLost :: seconds 5.1) onFoot
                    in
                    ( ( retried.graphics.retries, retried.graphics.lost ), Maybe.map .stage (shoreOf retried), Maybe.map .position (shoreOf retried) )
                        |> Expect.equal ( ( 1, False ), Just OnFoot, Maybe.map .position (shoreOf onFoot) )
            ]
        , describe "A new voyage"
            [ test "a new voyage starts with the party aboard and nothing held" <|
                \_ -> landingState fresh |> Expect.equal clean
            ]
        , describe "Anchor"
            [ test "the party cannot land with the ship not at anchor beside the island" <|
                \_ ->
                    ( (apply [ LandParty ] anchoredBeside).landParty == Aboard, (apply [ LandParty ] { anchoredBeside | anchored = False }).landParty )
                        |> Expect.equal ( False, Aboard )
            , test "the anchor weighed after the return lets the ship sail and no landing" <|
                \_ ->
                    let
                        weighed =
                            apply [ DropAnchor, LandParty ] backAboard
                    in
                    ( weighed.anchored, weighed.landParty ) |> Expect.equal ( False, Aboard )
            ]
        , describe "Two landings in one visit"
            [ test "landing again after the return starts a fresh landing walk from the ship's side" <|
                \_ ->
                    let
                        again =
                            apply [ LandParty ] backAboard
                    in
                    case ( shoreOf again, shoreOf landing ) of
                        ( Just second, Just first ) ->
                            ( ( second.stage, second.sinceLanded ), second.position, second.island )
                                |> Expect.equal ( ( Landing, 0 ), LandParty.shoreEdge island backAboard.state.position, first.island )

                        _ ->
                            Expect.fail "the party did not land again"
            , test "the second landing walk lasts the landing time again" <|
                \_ ->
                    let
                        again =
                            apply [ LandParty ] backAboard
                    in
                    ( Maybe.map .stage (shoreOf (apply (seconds 1) again)), Maybe.map .stage (shoreOf (apply (seconds 1.6) again)) )
                        |> Expect.equal ( Just Landing, Just OnFoot )
            ]
        ]
