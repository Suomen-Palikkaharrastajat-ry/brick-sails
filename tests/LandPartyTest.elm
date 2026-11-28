module LandPartyTest exposing (suite)

{-| The land party's pure core (`Sails.LandParty`): when the party may land
(`canLand`), where it lands (`landingSite`), and the island ground it walks
on (`Sails.IslandMesh.groundHeight`), checked against the shell's vertices.
-}

import Expect
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Sails.Archipelago as Archipelago
import Sails.IslandMesh as IslandMesh
import Sails.LandParty as LandParty exposing (LandingFacts, Party(..))
import Sails.Physics as Physics
import Sails.Types exposing (Island, IslandRole(..))
import Sails.World as World
import Test exposing (Test, describe, test)


isle : Island
isle =
    { x = 100, z = -40, radius = 20, height = 6, role = HarbourIsle }


skerry : Island
skerry =
    { isle | radius = 6, role = Skerry }


{-| A boat due east of the island (bearing 90), `gap` metres beyond the rock
it bumps off.
-}
boatAt : Island -> Float -> Vec3
boatAt isl gap =
    vec3 (isl.x + isl.radius + Physics.boatRadius + gap) 0 isl.z


ready : LandingFacts
ready =
    { racing = True
    , anchored = True
    , wrecked = False
    , boat = boatAt isle 2
    , island = Just isle
    }


horizontal : Vec3 -> Vec3 -> Float
horizontal a b =
    Vec3.distance (Vec3.setY 0 a) (Vec3.setY 0 b)


suite : Test
suite =
    describe "Sails.LandParty"
        [ describe "canLand"
            [ test "True when racing, anchored, whole and within reach of a harbour isle" <|
                \_ -> LandParty.canLand ready |> Expect.equal True
            , test "True on a treasure isle and on the hub too" <|
                \_ ->
                    [ TreasureIsle, Hub ]
                        |> List.map (\role -> LandParty.canLand { ready | island = Just { isle | role = role } })
                        |> Expect.equal [ True, True ]
            , test "True right at the edge of the reach" <|
                \_ -> LandParty.canLand { ready | boat = boatAt isle (LandParty.landingReach - 0.01) } |> Expect.equal True
            , test "False when not anchored" <|
                \_ -> LandParty.canLand { ready | anchored = False } |> Expect.equal False
            , test "False when not racing" <|
                \_ -> LandParty.canLand { ready | racing = False } |> Expect.equal False
            , test "False when wrecked" <|
                \_ -> LandParty.canLand { ready | wrecked = True } |> Expect.equal False
            , test "False too far from the shore" <|
                \_ -> LandParty.canLand { ready | boat = boatAt isle (LandParty.landingReach + 1) } |> Expect.equal False
            , test "False on a skerry" <|
                \_ -> LandParty.canLand { ready | island = Just skerry, boat = boatAt skerry 1 } |> Expect.equal False
            , test "False with no island" <|
                \_ -> LandParty.canLand { ready | island = Nothing } |> Expect.equal False
            ]
        , describe "landingSite"
            [ test "lies on the beach terrace on the island's side facing the boat" <|
                \_ ->
                    let
                        boat =
                            vec3 (isle.x + 15) 0 (isle.z + 20)

                        site =
                            LandParty.landingSite isle boat

                        centre =
                            vec3 isle.x 0 isle.z

                        toBoat =
                            Vec3.normalize (Vec3.sub boat centre)

                        toSite =
                            Vec3.normalize (Vec3.sub (Vec3.setY 0 site) centre)
                    in
                    Expect.all
                        [ \_ -> horizontal site centre |> Expect.within (Expect.Absolute 1.0e-6) (LandParty.landingShare * isle.radius)
                        , \_ -> Vec3.dot toBoat toSite |> Expect.within (Expect.Absolute 1.0e-9) 1
                        , \_ -> Vec3.getY site |> Expect.within (Expect.Absolute 1.0e-9) (Physics.beachHeight isle)
                        , \_ -> IslandMesh.groundHeight isle (horizontal site centre) |> Expect.within (Expect.Absolute 1.0e-9) (Physics.beachHeight isle)
                        ]
                        ()
            , test "due east of the island for a boat due east" <|
                \_ ->
                    LandParty.landingSite isle (boatAt isle 2)
                        |> Vec3.toRecord
                        |> (\p -> ( round (p.x * 1000), round (p.z * 1000) ))
                        |> Expect.equal ( round ((isle.x + LandParty.landingShare * isle.radius) * 1000), round (isle.z * 1000) )
            ]
        , describe "nearestIsland"
            [ test "picks the island whose shore is nearest, with its index" <|
                \_ ->
                    LandParty.nearestIsland [ { skerry | x = 0, z = 0 }, isle ] (boatAt isle 3)
                        |> Maybe.map Tuple.first
                        |> Expect.equal (Just 1)
            ]
        , test "the party starts aboard" <|
            \_ -> LandParty.aboard |> Expect.equal Aboard
        , describe "IslandMesh.groundHeight"
            [ test "matches every vertex of the shell for each role" <|
                \_ ->
                    let
                        palette =
                            World.islandPalette Archipelago.defaultCourse.map

                        mismatches isl =
                            IslandMesh.triangles palette isl
                                |> List.concatMap (\( a, b, c ) -> [ a, b, c ])
                                |> List.filter
                                    (\v ->
                                        let
                                            p =
                                                Vec3.toRecord v.position
                                        in
                                        abs (IslandMesh.groundHeight isl (sqrt (p.x * p.x + p.z * p.z)) - p.y) > 1.0e-6
                                    )
                                |> List.length
                    in
                    [ Hub, HarbourIsle, TreasureIsle, Skerry ]
                        |> List.map (\role -> mismatches { isle | role = role })
                        |> Expect.equal [ 0, 0, 0, 0 ]
            , test "beach terrace, grass plateau and summit at their band radii" <|
                \_ ->
                    [ IslandMesh.groundHeight isle (0.9 * isle.radius)
                    , IslandMesh.groundHeight isle (0.6 * isle.radius)
                    , IslandMesh.groundHeight isle 0
                    ]
                        |> List.map (\h -> round (h * 1000))
                        |> Expect.equal
                            [ round (Physics.beachHeight isle * 1000)
                            , round ((0.58 * isle.height - 0.6) * 1000)
                            , round ((-0.6 + 0.94 * isle.height) * 1000)
                            ]
            , test "halfway up the hill slope is halfway between grass and summit" <|
                \_ ->
                    let
                        -- HarbourIsle: grass plateau inner edge 0.37R, hill top 0.24R.
                        mid =
                            0.5 * (0.37 + 0.24) * isle.radius
                    in
                    IslandMesh.groundHeight isle mid
                        |> Expect.within (Expect.Absolute 1.0e-6) (0.5 * ((0.58 * isle.height - 0.6) + (-0.6 + 0.94 * isle.height)))
            ]
        ]
