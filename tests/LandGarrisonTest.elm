module LandGarrisonTest exposing (suite)

{-| The red and blue coats on the islands of the land party minigame stay
on every sea setting (`Sails.Difficulty`): with a hostile fleet the band
lands from the nearest hostile ship (red or blue coats, the player sailing
as the pirates), and on a sea without one (`NoNpcs`, `FriendlyNpcs`) the
island's own garrison lands (`LandParty.garrisonLanding`).
-}

import Expect
import I18n exposing (Language(..))
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Difficulty as Difficulty exposing (Difficulty)
import Sails.I18n as T
import Sails.LandParty as LandParty exposing (Party(..))
import Sails.Physics as Physics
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


{-| On the given sea, anchored beside the island, the party landing.
-}
ashoreOn : Difficulty -> SailModel
ashoreOn difficulty =
    let
        m =
            Sail.setDifficulty difficulty fresh

        state =
            m.state
    in
    Tuple.first
        (Sail.update LandParty
            { m
                | state = { state | position = besideIsland island, speed = 0 }
                , anchored = True
            }
        )


{-| 20 ms frames until the band has landed (the frame it lands on), at
most `frames` of them.
-}
untilLanded : Int -> SailModel -> SailModel
untilLanded frames m =
    if frames <= 0 || Maybe.map .landed m.band == Just True then
        m

    else
        untilLanded (frames - 1) (Tuple.first (Sail.update (Tick 20) m))


coatsLanded : Difficulty -> Test
coatsLanded difficulty =
    test ("red or blue coats land on the island on the " ++ Difficulty.toString difficulty ++ " sea") <|
        \_ ->
            let
                m =
                    untilLanded (50 * 20) (ashoreOn difficulty)

                pirates =
                    Maybe.map .pirates m.band |> Maybe.withDefault []

                onIsland p =
                    sqrt ((Vec3.getX p - island.x) ^ 2 + (Vec3.getZ p - island.z) ^ 2) <= island.radius

                coatToasts =
                    [ T.bandLandedToast RedCoats En, T.bandLandedToast BlueCoats En ]
            in
            Expect.all
                [ \_ -> Expect.notEqual Aboard m.landParty
                , \_ -> Expect.equal (Just True) (Maybe.map .landed m.band)
                , \_ -> Expect.equal LandParty.bandSize (List.length pirates)
                , \_ -> Expect.equal True (List.all onIsland pirates)
                , \_ -> Expect.equal True (List.any (\t -> Maybe.map Tuple.first m.toast == Just t) coatToasts)
                ]
                ()


suite : Test
suite =
    describe "Island red and blue coats on every sea setting"
        [ describe "the band lands" (List.map coatsLanded Difficulty.all)
        , test "a sea without a hostile fleet has no hostile ships, so the garrison is needed" <|
            \_ ->
                Expect.equal [ 0, 0 ]
                    (List.map (\d -> List.length (Sail.setDifficulty d fresh).pirates) [ Difficulty.NoNpcs, Difficulty.FriendlyNpcs ])
        , test "the garrison is red or blue coats, alternating by island, never the player's faction" <|
            \_ ->
                Expect.equal
                    [ RedCoats, BlueCoats, RedCoats, BlueCoats, BlueCoats, RedCoats ]
                    [ LandParty.garrisonFaction Pirates 0
                    , LandParty.garrisonFaction Pirates 1
                    , LandParty.garrisonFaction Pirates 2
                    , LandParty.garrisonFaction RedCoats 0
                    , LandParty.garrisonFaction RedCoats 1
                    , LandParty.garrisonFaction BlueCoats 3
                    ]
        , test "the garrison lands across the island from the party, on the island" <|
            \_ ->
                let
                    party =
                        vec3 (island.x + island.radius * 0.5) 0 island.z

                    l =
                        LandParty.garrisonLanding Pirates 0 island party
                in
                Expect.all
                    [ \_ -> Expect.lessThan island.x (Vec3.getX l.shore)
                    , \_ -> Expect.equal l.shore l.ship
                    ]
                    ()
        ]
