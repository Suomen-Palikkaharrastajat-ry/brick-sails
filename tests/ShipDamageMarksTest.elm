module ShipDamageMarksTest exposing (suite)

{-| Every shootable thing shows the same durability bar after a hit
(`Sails.DamageMarks`, as the docks always have): a harbour's pier, a
building or town pier, a pirate ship, the ghost ship, another player's ship
(a hit flash: its hull lives in its own game) and the player's own boat.
The bars share one pool, capped at `DamageMarks.poolSize`, and are gone
`DamageMarks.markSeconds` after the hit.
-}

import Dict
import Expect
import Game.Multiplayer exposing (RemotePlayer, Role(..), RoomState, RoomStatus(..))
import I18n exposing (Language(..))
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.CameraRig as CameraRig
import Sails.CannonPick as CannonPick
import Sails.DamageMarks as DamageMarks
import Sails.GhostShip as GhostShip
import Sails.Harbours as Harbours
import Sails.Hull as Hull
import Sails.Pirates as Pirates exposing (Pirate)
import Sails.Structures as Structures exposing (Kind(..))
import Sails.Types exposing (Cannonball)
import Test exposing (Test, describe, test)


sail : Maybe RoomState -> SailModel
sail maybeRoom =
    Sail.initSail En Boats.default Archipelago.defaultCourse True maybeRoom { available = False, enabled = False } 800 600


frame : Float
frame =
    1 / 60


step : SailModel -> SailModel
step m =
    Tuple.first (Sail.update (Tick (frame * 1000)) m)


steps : Int -> SailModel -> SailModel
steps n m =
    List.foldl (\_ x -> step x) m (List.range 1 n)


{-| Under way (the race starts at once), with no pirates about unless a
test keeps them.
-}
underWay : SailModel
underWay =
    steps 200 (sail Nothing)


calm : SailModel -> SailModel
calm m =
    { m | pirates = [] }


ball : Int -> Int -> Vec3 -> Cannonball
ball slot id at =
    { id = id, sourceSlot = slot, position = at, velocity = vec3 0 0 0, age = 0 }


{-| One frame with `balls` in the air.
-}
shoot : List Cannonball -> SailModel -> SailModel
shoot balls m =
    step { m | cannonballs = balls }


marks : SailModel -> List ( String, Int, Int )
marks m =
    List.map (\k -> ( k.key, k.left, k.total )) m.damageMarks


pirateAt : SailModel -> Pirate -> Vec3
pirateAt m p =
    (Pirates.stateAt (m.simTime + frame) p).position


remote : Int -> Vec3 -> RemotePlayer
remote slot at =
    { slot = slot
    , id = "p" ++ String.fromInt slot
    , name = "P" ++ String.fromInt slot
    , vehicleId = ""
    , vehicleReady = True
    , vehicleLoaded = True
    , position = at
    , rotation = vec3 0 0 0
    , speed = 0
    , progress = 0
    , finished = False
    , finishTime = Nothing
    }


inRoom : Vec3 -> SailModel
inRoom mateAt =
    sail
        (Just
            { roomId = "CREW42"
            , courseId = "island-loop"
            , role = JoinedPlayer
            , mySlot = 1
            , status = InRace
            , countdown = 0
            , players = [ remote 1 (vec3 0 0 1000), remote 2 mateAt ]
            , maxPlayers = 4
            , events = []
            }
        )


{-| The bar's height over the water at `at`.
-}
above : Vec3 -> SailModel -> List Float
above at m =
    List.map (\k -> Vec3.getY k.position - Vec3.getY at) m.damageMarks


{-| Where on an 800 x 600 screen (y down from the top) the follow camera of
`m` shows `point`, if in front of it.
-}
screenY : SailModel -> Vec3 -> Maybe Float
screenY m point =
    CannonPick.projectToScreen (CameraRig.followView m.follow) 800 600 point
        |> Maybe.map .y


onScreen : Maybe Float -> Bool
onScreen y =
    case y of
        Just v ->
            v >= 0 && v <= 600

        Nothing ->
            False


{-| The bar over pirate `p` as the view places it (`DamageMarks.inSight`),
for an NPC frigate's size (9.8 m long, about 15 m tall).
-}
pirateBarInSight : SailModel -> Pirate -> Vec3
pirateBarInSight m p =
    DamageMarks.inSight (CameraRig.followView m.follow) 5.4 15 (Pirates.stateAt m.simTime p).position


suite : Test
suite =
    describe "Durability bars over every shootable thing"
        [ test "a dock still shows its bar as before: hits left of hitsToDestroy, 4.2 m up" <|
            \_ ->
                case Harbours.footprints underWay.course |> List.drop 1 |> List.head of
                    Just ( i, fp ) ->
                        shoot [ ball 1 900 (vec3 fp.x 1 fp.z) ] (calm underWay)
                            |> Expect.all
                                [ \m -> Expect.equal [ ( "harbour:" ++ String.fromInt i, Harbours.hitsToDestroy - 1, Harbours.hitsToDestroy ) ] (marks m)
                                , \m -> Expect.equal [ vec3 fp.x 4.2 fp.z ] (List.map .position m.damageMarks)
                                ]

                    Nothing ->
                        Expect.fail "no second harbour"
        , test "a building shows its bar over its top" <|
            \_ ->
                case underWay.structures.structures |> List.filter (\s -> s.kind == Cottage) |> List.head of
                    Just s ->
                        shoot [ ball 1 900 (Vec3.add (Structures.aimPoint s) (vec3 0 0.6 0)) ] (calm underWay)
                            |> Expect.all
                                [ \m -> Expect.equal [ ( "structure:" ++ String.fromInt s.id, Structures.durability Cottage - 1, Structures.durability Cottage ) ] (marks m)
                                , \m -> Expect.equal [ Structures.topPoint s ] (List.map .position m.damageMarks)
                                ]

                    Nothing ->
                        Expect.fail "no dockhouse"
        , test "a pirate ship shows its hits left of hitsToSink, high over its deck" <|
            \_ ->
                case underWay.pirates of
                    p :: _ ->
                        let
                            at =
                                pirateAt underWay p
                        in
                        shoot [ ball 1 900 (Vec3.add at (vec3 0 1.5 0)) ] underWay
                            |> Expect.all
                                [ \m -> Expect.equal [ ( "ship:" ++ String.fromInt (Pirates.shipSlot p.id), Pirates.hitsToSink - 1, Pirates.hitsToSink ) ] (marks m)
                                , \m -> Expect.equal True (List.all (\h -> h > 5) (above at m))
                                ]

                    [] ->
                        Expect.fail "no pirates"
        , test "the bar of a pirate sunk by its last hit shows none left" <|
            \_ ->
                case underWay.pirates of
                    p :: _ ->
                        List.foldl (\i m -> shoot [ ball 1 (900 + i) (Vec3.add (pirateAt m p) (vec3 0 1.5 0)) ] m) underWay (List.range 1 Pirates.hitsToSink)
                            |> Expect.all
                                [ \m -> Expect.equal [ p.id ] m.piratesSunk
                                , \m -> Expect.equal [ ( "ship:" ++ String.fromInt (Pirates.shipSlot p.id), 0, Pirates.hitsToSink ) ] (marks m)
                                ]

                    [] ->
                        Expect.fail "no pirates"
        , test "the ghost ship shows its bar, emptied, as the hit banishes it" <|
            \_ ->
                let
                    m0 =
                        calm underWay

                    g =
                        m0.ghostShip

                    gs =
                        g.state

                    here =
                        vec3 0 0 -600

                    haunted =
                        { m0 | ghostShip = { g | active = True, state = { gs | position = here } } }
                in
                shoot [ ball 1 900 (Vec3.add here (vec3 0 1.5 0)) ] haunted
                    |> Expect.all
                        [ \m -> Expect.equal True m.ghostShip.banished
                        , \m -> Expect.equal [ ( "ship:" ++ String.fromInt GhostShip.ghostShipSlot, 0, 1 ) ] (marks m)
                        ]
        , test "another player's ship shows the bar as a hit flash (its hull is in its own game)" <|
            \_ ->
                let
                    here =
                        vec3 0 0 -600
                in
                shoot [ ball 1 900 (Vec3.add here (vec3 0 1.5 0)) ] (calm (inRoom here))
                    |> Expect.all
                        [ \m -> Expect.equal [ "ship:2" ] (List.map .key m.damageMarks)
                        , \m -> Expect.equal [ True ] (List.map DamageMarks.isFlashOnly m.damageMarks)
                        , \m -> Expect.equal [ 1 ] (List.map DamageMarks.fraction m.damageMarks)
                        ]
        , test "the player's own boat shows its hull left after an enemy hit" <|
            \_ ->
                let
                    m0 =
                        calm underWay
                in
                shoot [ ball (Pirates.shipSlot 0) 900 (Vec3.add m0.state.position (vec3 0 1 0)) ] m0
                    |> Expect.all
                        [ \m -> Expect.lessThan 100 (Hull.percent m.hull)
                        , \m -> Expect.equal [ ( "ship:1", Hull.percent m.hull, 100 ) ] (marks m)
                        ]
        , test "a hit pirate's bar shows on screen with its hits left, not over its masts out of view" <|
            \_ ->
                case underWay.pirates of
                    p :: _ ->
                        shoot [ ball 1 900 (Vec3.add (pirateAt underWay p) (vec3 0 1.5 0)) ] underWay
                            |> Expect.all
                                [ \m -> Expect.equal [ 2 / 3 ] (List.map DamageMarks.fraction m.damageMarks)
                                , \m -> Expect.equal [ False ] (List.map (.position >> screenY m >> onScreen) m.damageMarks)
                                , \m -> Expect.equal True (onScreen (screenY m (pirateBarInSight m p)))
                                ]

                    [] ->
                        Expect.fail "no pirates"
        , test "every pirate's bar the camera can see is on screen, at least the docks' height over the water" <|
            \_ ->
                underWay.pirates
                    |> List.filter (\p -> onScreen (screenY underWay (Vec3.add (Pirates.stateAt underWay.simTime p).position (vec3 0 4.2 0))))
                    |> List.map (\p -> ( onScreen (screenY underWay (pirateBarInSight underWay p)), Vec3.getY (pirateBarInSight underWay p) - Vec3.getY (Pirates.stateAt underWay.simTime p).position >= 4.2 - 1.0e-6 ))
                    |> (\seen -> ( List.isEmpty seen, List.all (\b -> b == ( True, True )) seen ))
                    |> Expect.equal ( False, True )
        , test "a sunk pirate's bar goes with it: no bar markSeconds after the last hit" <|
            \_ ->
                case underWay.pirates of
                    p :: _ ->
                        List.foldl (\i m -> shoot [ ball 1 (900 + i) (Vec3.add (pirateAt m p) (vec3 0 1.5 0)) ] m) underWay (List.range 1 Pirates.hitsToSink)
                            |> steps (ceiling (DamageMarks.markSeconds / frame) + 1)
                            |> Expect.all
                                [ \m -> Expect.equal [ p.id ] m.piratesSunk
                                , \m -> Expect.equal [] (marks m)
                                ]

                    [] ->
                        Expect.fail "no pirates"
        , test "a peaceful ship takes the hit as a pirate does: a bar and a hit counted" <|
            \_ ->
                let
                    m0 =
                        { underWay | traffic = underWay.pirates, pirates = [] }
                in
                case m0.traffic of
                    p :: _ ->
                        shoot [ ball 1 900 (Vec3.add (pirateAt m0 p) (vec3 0 1.5 0)) ] m0
                            |> Expect.all
                                [ \m -> Expect.equal [ ( "ship:" ++ String.fromInt (Pirates.shipSlot p.id), Pirates.hitsToSink - 1, Pirates.hitsToSink ) ] (List.filter (\( key, _, _ ) -> String.startsWith "ship:" key) (marks m))
                                , \m -> Expect.equal (Dict.fromList [ ( Pirates.shipSlot p.id, 1 ) ]) m.pirateHits
                                , \m -> Expect.equal [] (List.filter (\b -> b.id == 900) m.cannonballs)
                                ]

                    [] ->
                        Expect.fail "no ships"
        , test "the bars are gone markSeconds after the hit" <|
            \_ ->
                case underWay.pirates of
                    p :: _ ->
                        shoot [ ball 1 900 (Vec3.add (pirateAt underWay p) (vec3 0 1.5 0)) ] underWay
                            |> steps (ceiling (DamageMarks.markSeconds / frame) + 1)
                            |> .damageMarks
                            |> Expect.equal []

                    [] ->
                        Expect.fail "no pirates"
        , test "ships and structures share one pool, capped at poolSize" <|
            \_ ->
                let
                    m0 =
                        underWay

                    shipBalls m =
                        List.indexedMap (\i p -> ball 1 (900 + i) (Vec3.add (pirateAt m p) (vec3 0 1.5 0))) m0.pirates

                    buildingBalls =
                        m0.structures.structures
                            |> List.filter (\s -> Structures.isBuilding s.kind)
                            |> List.take 3
                            |> List.indexedMap (\i s -> ball 1 (950 + i) (Vec3.add (Structures.aimPoint s) (vec3 0 0.6 0)))
                in
                shoot (shipBalls m0 ++ buildingBalls) m0
                    |> .damageMarks
                    |> List.length
                    |> Expect.equal DamageMarks.poolSize
        ]
