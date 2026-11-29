module LandPirateTest exposing (suite)

{-| The pirate band after the land party (`Sails.LandParty.Band` and
`Pages.Sail`): once the party has been on foot for `LandParty.pirateDelay`
(12 s), the nearest hostile ship afloat (any faction but the player's)
lands two pirates on the shore point facing it, who walk at the party at
0.8 times its pace. A pirate within 1.5 m catches the party: it pays
`Coins.pirateBoarded` (never below 0) and goes aboard, keeping the treasure
it dug up. One band per visit; an outrunning party is not caught. A sea
with no hostile fleet at all never lands anyone: the sea stays peaceful.
-}

import Expect
import I18n exposing (Language(..))
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Coins as Coins
import Sails.Difficulty as Difficulty
import Sails.HUD as HUD
import Sails.I18n as T
import Sails.IslandMesh as IslandMesh
import Sails.LandParty as LandParty exposing (Party(..), Stage(..))
import Sails.Physics as Physics
import Sails.Pirates as Pirates exposing (Pirate)
import Sails.Types exposing (Faction(..), Island, IslandRole(..))
import Test exposing (Test, describe, test)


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
                    && (LandParty.nearestIsland fresh.course.islands (besideIsland isl) |> Maybe.map Tuple.first)
                    == Just i
            )
        |> List.head
        |> Maybe.withDefault ( 0, { x = 0, z = 0, radius = 1, height = 1, role = HarbourIsle } )


island : Island
island =
    Tuple.second landable


{-| A ship standing still (a patrol circle of radius 0) at a point.
-}
shipAt : Int -> Faction -> ( Float, Float ) -> Pirate
shipAt id faction ( x, z ) =
    { id = id
    , centreX = x
    , centreZ = z
    , radius = 0
    , lapSeconds = 12
    , phase = 0
    , direction = 1
    , faction = faction
    , kind = Pirates.Sloop
    }


{-| Across the island from the boat (the boat lies on its +X side), far
beyond the guns' `Pirates.reach` of the boat.
-}
farSide : Float -> ( Float, Float )
farSide off =
    ( island.x - island.radius - 40, island.z + off )


apply : List SailMsg -> SailModel -> SailModel
apply msgs m =
    List.foldl (\msg x -> Tuple.first (Sail.update msg x)) m msgs


{-| `s` seconds of 20 ms frames.
-}
seconds : Float -> List SailMsg
seconds s =
    List.repeat (round (s * 50)) (Tick 20)


{-| Anchored beside the island, with the given fleet, the party landing.
-}
landingWith : List Pirate -> SailModel
landingWith fleet =
    let
        state =
            fresh.state
    in
    apply [ LandParty ]
        { fresh
            | state = { state | position = besideIsland island, speed = 0 }
            , anchored = True
            , cannonCooldown = 0
            , pirates = fleet
            , piratesSunk = []
        }


blueFar : List Pirate
blueFar =
    [ shipAt 0 BlueCoats (farSide 0) ]


shoreOf : SailModel -> Maybe LandParty.Shore
shoreOf m =
    case m.landParty of
        Ashore shore ->
            Just shore

        Aboard ->
            Nothing


landed : SailModel -> Bool
landed m =
    Maybe.map .landed m.band == Just True


flat : Vec3 -> Vec3 -> Float
flat a b =
    sqrt ((Vec3.getX a - Vec3.getX b) ^ 2 + (Vec3.getZ a - Vec3.getZ b) ^ 2)


{-| The party on foot (just past the landing walk) with a landed band
whose pirate stands on it, and the progress given.
-}
caughtNext : (SailModel -> SailModel) -> SailModel
caughtNext adjust =
    let
        onFoot =
            apply (seconds 1.6) (landingWith blueFar)

        at =
            shoreOf onFoot |> Maybe.map .position |> Maybe.withDefault (vec3 0 0 0)
    in
    adjust
        { onFoot
            | band =
                Just
                    { pirates = [ Vec3.add at (vec3 0.5 0 0), Vec3.add at (vec3 9 0 0) ]
                    , heading = 0
                    , speed = 0
                    , sinceLanded = 12
                    , landed = True
                    }
        }


withCoins : Int -> SailModel -> SailModel
withCoins coins m =
    let
        p =
            m.progress
    in
    { m | progress = { p | coins = coins } }


{-| A flat open island for the pure chase tests.
-}
plain : Island
plain =
    { x = 0, z = 0, radius = 200, height = 4, role = HarbourIsle }


openGround : LandParty.Ground
openGround =
    { island = plain, obstacles = [] }


partyAt : Vec3 -> LandParty.Shore
partyAt p =
    { island = 0
    , stage = OnFoot
    , position = p
    , heading = 0
    , speed = 0
    , landingSpot = p
    , sinceLanded = 20
    , landFrom = p
    , returnTo = p
    }


bandAt : List Vec3 -> LandParty.Band
bandAt ps =
    { pirates = ps, heading = 0, speed = 0, sinceLanded = 12, landed = True }


{-| On the NoNpcs sea (no hostile ships at all), anchored beside each
island the party can land on, the party lands and then stays on foot for
60 s: the band never lands, and no pirate or coat ever comes ashore.
-}
noNpcsNeverLands : Test
noNpcsNeverLands =
    test "on a sea with no hostile ships the band never lands, on any island, over 60 s" <|
        \_ ->
            let
                sea =
                    Sail.setDifficulty Difficulty.NoNpcs fresh

                islandsToLand =
                    sea.course.islands
                        |> List.indexedMap Tuple.pair
                        |> List.filter
                            (\( i, isl ) ->
                                isl.role
                                    /= Skerry
                                    && (LandParty.nearestIsland sea.course.islands (besideIsland isl) |> Maybe.map Tuple.first)
                                    == Just i
                            )
                        |> List.map Tuple.second

                run isl =
                    let
                        st =
                            sea.state

                        m0 =
                            apply [ LandParty ]
                                { sea | state = { st | position = besideIsland isl, speed = 0 }, anchored = True }

                        m =
                            apply (seconds 60) m0
                    in
                    { walked = m0.landParty /= Aboard
                    , bandLanded = Maybe.map .landed m.band == Just True
                    , crowd = Maybe.map (.pirates >> List.length) m.band |> Maybe.withDefault 0
                    }

                results =
                    List.map run islandsToLand
            in
            Expect.all
                [ \_ -> Expect.greaterThan 0 (List.length islandsToLand)
                , \_ -> Expect.equal True (List.all .walked results)
                , \_ -> Expect.equal 0 (List.length (List.filter .bandLanded results))
                , \_ -> Expect.equal 0 (List.sum (List.map .crowd results))
                ]
                ()


suite : Test
suite =
    describe "Pirate band after the land party"
        [ noNpcsNeverLands
        , test "no band lands before the party has been on foot for 12 s" <|
            \_ ->
                let
                    m =
                        landingWith blueFar
                in
                Expect.all
                    [ \_ -> Expect.equal (Just LandParty.newBand) m.band
                    , \_ -> Expect.equal False (landed (apply (seconds 13.3) m))
                    , \_ -> Expect.equal True (landed (apply (seconds 13.7) m))
                    ]
                    ()
        , test "the band's landing is announced by the ship's faction" <|
            \_ ->
                let
                    before =
                        apply (seconds 13.3) (landingWith blueFar)

                    after =
                        apply (List.repeat 30 (Tick 20)) before
                in
                Expect.equal (Just (T.bandLandedToast BlueCoats En)) (Maybe.map Tuple.first after.toast)
        , test "the band warning shows as a pirate badge from the party" <|
            \_ ->
                apply (seconds 13.7) (landingWith blueFar)
                    |> Sail.buildHudGoals
                    |> List.any (\g -> g.kind == HUD.PirateGoal && g.distanceM < 2 * island.radius)
                    |> Expect.equal True
        , test "nobody lands while every hostile ship is sunk, nor from a ship of the player's faction" <|
            \_ ->
                let
                    m =
                        landingWith [ shipAt 0 BlueCoats (farSide 0), shipAt 1 RedCoats (farSide 5), shipAt 2 Pirates (farSide -5) ]

                    sunk =
                        { m | piratesSunk = [ 0, 1 ] }
                in
                Expect.all
                    [ \_ -> Expect.equal Pirates fresh.playerFaction
                    , \_ -> Expect.equal False (landed (apply (seconds 20) sunk))
                    ]
                    ()
        , test "the band comes from the nearest hostile ship, not a nearer ship of the player's faction" <|
            \_ ->
                let
                    party =
                        vec3 0 0 0

                    near =
                        vec3 60 0 0

                    mid =
                        vec3 0 0 -90

                    far =
                        vec3 -150 0 0
                in
                Expect.equal
                    (Just { faction = BlueCoats, ship = mid, shore = LandParty.landingSite plain mid })
                    (LandParty.pirateLanding Pirates plain party [ ( Pirates, near ), ( RedCoats, far ), ( BlueCoats, mid ) ])
        , test "in the voyage, the band lands on the shore facing the nearest hostile ship" <|
            \_ ->
                let
                    nearer =
                        shipAt 0 RedCoats (farSide 0)

                    further =
                        shipAt 1 BlueCoats ( island.x, island.z + island.radius + 80 )

                    -- A player's-faction ship off the boat's side, nearer still.
                    own =
                        shipAt 2 Pirates ( island.x + island.radius + 30, island.z )

                    m =
                        apply (seconds 13.56) (landingWith [ nearer, further, own ])

                    site =
                        LandParty.landingSite island (vec3 (island.x - island.radius - 40) 0 island.z)
                in
                case m.band of
                    Just b ->
                        Expect.all
                            [ \_ -> Expect.equal True b.landed
                            , \_ -> Expect.equal LandParty.bandSize (List.length b.pirates)
                            , \_ -> Expect.atMost 1.5 (List.map (flat site) b.pirates |> List.maximum |> Maybe.withDefault 99)
                            , \_ -> Expect.equal (Just (T.bandLandedToast RedCoats En)) (Maybe.map Tuple.first m.toast)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "no band"
        , test "the band lands on the island's ground, two pirates" <|
            \_ ->
                case LandParty.pirateLanding Pirates island (vec3 island.x 0 island.z) [ ( BlueCoats, vec3 (island.x - island.radius - 40) 0 island.z ) ] of
                    Just l ->
                        let
                            b =
                                LandParty.landBand island (vec3 island.x 0 island.z) l LandParty.newBand
                        in
                        Expect.all
                            [ \_ -> Expect.equal 2 (List.length b.pirates)
                            , \_ ->
                                b.pirates
                                    |> List.map (\p -> abs (Vec3.getY p - IslandMesh.groundHeight island (flat p (vec3 island.x 0 island.z))))
                                    |> List.maximum
                                    |> Maybe.withDefault 1
                                    |> Expect.atMost 1.0e-9
                            ]
                            ()

                    Nothing ->
                        Expect.fail "no landing"
        , test "caught: the party pays 15 coins and goes aboard, the band gone" <|
            \_ ->
                let
                    m =
                        apply [ Tick 20 ] (caughtNext (withCoins 40))
                in
                Expect.all
                    [ \_ -> Expect.equal (40 - Coins.pirateBoarded) m.progress.coins
                    , \_ -> Expect.equal Aboard m.landParty
                    , \_ -> Expect.equal Nothing m.band
                    , \_ -> Expect.equal (Just (T.partyCaughtToast En 15)) (Maybe.map Tuple.first m.toast)
                    ]
                    ()
        , test "caught with fewer than 15 coins: the purse goes to 0, never below" <|
            \_ ->
                let
                    m =
                        apply [ Tick 20 ] (caughtNext (withCoins 6))
                in
                Expect.all
                    [ \_ -> Expect.equal 0 m.progress.coins
                    , \_ -> Expect.equal Aboard m.landParty
                    ]
                    ()
        , test "caught: the walk keys and the Walk button are let go" <|
            \_ ->
                let
                    m =
                        apply [ Tick 20 ] (caughtNext (\x -> { x | keyWalkForward = True, keyWalkBack = True, touchWalk = True }))
                in
                Expect.equal ( False, False, False ) ( m.keyWalkForward, m.keyWalkBack, m.touchWalk )
        , test "caught: treasure already dug up is kept" <|
            \_ ->
                let
                    keepFound x =
                        let
                            p =
                                x.progress
                        in
                        { x | progress = { p | landFound = [ Tuple.first landable ], coins = 30 } }

                    m =
                        apply [ Tick 20 ] (caughtNext keepFound)
                in
                Expect.all
                    [ \_ -> Expect.equal [ Tuple.first landable ] m.progress.landFound
                    , \_ -> Expect.equal 15 m.progress.coins
                    ]
                    ()
        , test "one band per visit: a landed band never lands again; the next visit starts afresh" <|
            \_ ->
                let
                    shore =
                        partyAt (vec3 0 0 0)

                    b =
                        bandAt [ vec3 50 0 0 ]

                    later =
                        LandParty.pirateStep 30 plain shore b

                    landedOnce =
                        apply (seconds 13.7) (landingWith blueFar)

                    afterFrame =
                        apply [ Tick 20 ] landedOnce

                    again =
                        apply [ LandParty ] { landedOnce | landParty = Aboard, band = Nothing }
                in
                Expect.all
                    [ \_ -> Expect.equal False (LandParty.bandDue shore later)
                    , \_ -> Expect.equal True later.landed
                    , \_ -> Expect.equal (Maybe.map (.pirates >> List.length) landedOnce.band) (Maybe.map (.pirates >> List.length) afterFrame.band)
                    , \_ -> Expect.equal (Just LandParty.newBand) again.band
                    ]
                    ()
        , test "the band walks at 0.8 times the walking pace, 2 m/s" <|
            \_ ->
                let
                    shore =
                        partyAt (vec3 30 0 0)

                    after =
                        List.foldl (\_ b -> LandParty.pirateStep 0.02 plain shore b) (bandAt [ vec3 0 0 0 ]) (List.range 1 50)
                in
                Expect.all
                    [ \_ -> Expect.within (Expect.Absolute 1.0e-9) (0.8 * LandParty.walkSpeed) LandParty.bandSpeed
                    , \_ -> Expect.within (Expect.Absolute 1.0e-6) 2.0 (List.head after.pirates |> Maybe.map Vec3.getX |> Maybe.withDefault 0)
                    , \_ -> Expect.within (Expect.Absolute 1.0e-6) 2.0 after.speed
                    ]
                    ()
        , test "a party that outruns the band is not caught" <|
            \_ ->
                let
                    run ( shore, band, caught ) =
                        let
                            s =
                                LandParty.step 0.02 { forward = True, back = False, turn = 0 } openGround shore

                            b =
                                LandParty.pirateStep 0.02 plain s band
                        in
                        ( s, b, caught || LandParty.captured s b )

                    ( endShore, endBand, everCaught ) =
                        List.foldl (\_ acc -> run acc) ( partyAt (vec3 -60 0 0), bandAt [ vec3 -63 0 0 ], False ) (List.range 1 1000)
                in
                Expect.all
                    [ \_ -> Expect.equal False everCaught
                    , \_ -> Expect.greaterThan 6 (List.head endBand.pirates |> Maybe.map (flat endShore.position) |> Maybe.withDefault 0)
                    ]
                    ()
        , test "a party standing still is caught" <|
            \_ ->
                let
                    shore =
                        partyAt (vec3 0 0 0)

                    after =
                        List.foldl (\_ b -> LandParty.pirateStep 0.02 plain shore b) (bandAt [ vec3 4 0 0 ]) (List.range 1 75)
                in
                Expect.equal True (LandParty.captured shore after)
        , test "the band stands still while the party heads back to the ship" <|
            \_ ->
                let
                    shore =
                        partyAt (vec3 0 0 0)

                    b =
                        bandAt [ vec3 5 0 0 ]
                in
                Expect.all
                    [ \_ -> Expect.equal b.pirates (LandParty.pirateStep 1 plain { shore | stage = Returning } b).pirates
                    , \_ -> Expect.equal False (LandParty.captured { shore | stage = Returning } (bandAt [ vec3 0 0 0 ]))
                    ]
                    ()
        ]
