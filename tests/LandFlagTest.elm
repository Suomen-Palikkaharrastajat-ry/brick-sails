module LandFlagTest exposing (suite)

{-| The land party flag (`LandParty.canLand`, the HUD's "Land party"
button) shows whenever the boat lies at anchor close to an island it may
land on: anywhere a harbour lets it moor (the harbour's circle, 3 m off the
shore, 10 m round), and next to a landable island although a skerry's rock
is nearer.
-}

import Dict
import Expect
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.LandParty as LandParty exposing (Party(..))
import Sails.Physics as Physics
import Sails.Types exposing (Island, IslandRole(..))
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


fresh : SailModel
fresh =
    Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing Nothing { available = False, enabled = False } 800 600


isle : Island
isle =
    { x = 100, z = -40, radius = 20, height = 6, role = HarbourIsle }


{-| A boat due east of an island, `gap` metres beyond the rock it bumps off.
-}
boatAt : Island -> Float -> Vec3
boatAt isl gap =
    vec3 (isl.x + isl.radius + Physics.boatRadius + gap) 0 isl.z


facts : List Island -> Vec3 -> LandParty.LandingFacts
facts islands boat =
    { racing = True
    , anchored = True
    , wrecked = False
    , boat = boat
    , island = LandParty.landingIsland islands boat |> Maybe.map Tuple.second
    }


unanchored : LandParty.LandingFacts -> LandParty.LandingFacts
unanchored f =
    { f | anchored = False }


{-| The page anchored at a point, racing.
-}
anchoredAt : Vec3 -> SailModel
anchoredAt p =
    let
        state =
            fresh.state
    in
    { fresh | state = { state | position = p, speed = 0 }, anchored = True }


flags : SailModel -> Query.Multiple SailMsg
flags m =
    Sail.viewSail m
        { onReturnToShipyard = ReturnToShipyard
        , onRestartCourse = RestartCourse
        , onNewMap = NewMap
        , meshFor = \_ -> Nothing
        , remoteShip = \_ -> { mesh = Nothing, loading = False }
        , props = Dict.empty
        }
        |> Query.fromHtml
        |> Query.findAll [ Selector.attribute (Attr.attribute "data-testid" "land-party-button") ]


{-| Every point of a harbour's mooring circle (the waypoint and 8 points on
its rim, pulled 0.5 m in), outside the rock the boat bumps off.
-}
mooringPoints : List Vec3
mooringPoints =
    fresh.course.waypoints
        |> List.concatMap
            (\wp ->
                wp.position
                    :: List.map
                        (\k ->
                            let
                                a =
                                    degrees (45 * toFloat k)

                                r =
                                    wp.radius - 0.5
                            in
                            Vec3.add wp.position (vec3 (r * sin a) 0 (r * cos a))
                        )
                        (List.range 0 7)
            )
        |> List.filter
            (\p ->
                List.all
                    (\i -> sqrt ((Vec3.getX p - i.x) ^ 2 + (Vec3.getZ p - i.z) ^ 2) > i.radius + Physics.boatRadius)
                    fresh.course.islands
            )


suite : Test
suite =
    describe "The land party flag at anchor"
        [ test "shows when anchored anywhere in a harbour's mooring circle" <|
            \_ ->
                mooringPoints
                    |> List.filter (\p -> not (LandParty.canLand (facts fresh.course.islands p)))
                    |> List.map (\p -> ( round (Vec3.getX p), round (Vec3.getZ p) ))
                    |> Expect.equal []
        , test "the course has mooring points to check" <|
            \_ -> Expect.atLeast 9 (List.length mooringPoints)
        , test "shows next to a landable island although a skerry's rock is nearer" <|
            \_ ->
                let
                    boat =
                        boatAt isle 3

                    rock =
                        { x = Vec3.getX boat + 4, z = isle.z, radius = 1.5, height = 2, role = Skerry }

                    shoreDistance isl =
                        sqrt ((Vec3.getX boat - isl.x) ^ 2 + (Vec3.getZ boat - isl.z) ^ 2) - isl.radius
                in
                Expect.all
                    [ \_ -> Expect.lessThan (shoreDistance isle) (shoreDistance rock)
                    , \_ -> Expect.equal (Just ( 1, isle )) (LandParty.landingIsland [ rock, isle ] boat)
                    , \_ -> Expect.equal True (LandParty.canLand (facts [ rock, isle ] boat))
                    ]
                    ()
        , test "hidden when only a skerry is near, or when the island is out of reach" <|
            \_ ->
                let
                    rock =
                        { isle | radius = 6, role = Skerry }
                in
                Expect.all
                    [ \_ -> Expect.equal False (LandParty.canLand (facts [ rock ] (boatAt rock 1)))
                    , \_ -> Expect.equal False (LandParty.canLand (facts [ isle ] (boatAt isle (LandParty.landingReach + 1))))
                    , \_ -> Expect.equal False (LandParty.canLand (unanchored (facts [ isle ] (boatAt isle 1))))
                    ]
                    ()
        , test "the HUD shows the flag at anchor at every harbour of the course, and lands the party" <|
            \_ ->
                let
                    models =
                        List.map (\wp -> anchoredAt wp.position) fresh.course.waypoints

                    landed m =
                        case (Tuple.first (Sail.update LandParty m)).landParty of
                            Ashore _ ->
                                True

                            Aboard ->
                                False
                in
                Expect.all
                    ((\_ -> Expect.equal (List.map (\_ -> True) models) (List.map landed models))
                        :: List.map (\m _ -> flags m |> Query.count (Expect.equal 1)) models
                    )
                    ()
        , test "no flag while sailing past the same spot" <|
            \_ ->
                case fresh.course.waypoints of
                    wp :: _ ->
                        flags { fresh | state = (anchoredAt wp.position).state } |> Query.count (Expect.equal 0)

                    [] ->
                        Expect.fail "no harbours"
        ]
