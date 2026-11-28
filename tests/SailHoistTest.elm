module SailHoistTest exposing (suite)

{-| Lowering the sails (`Sails.ShipMesh.sailHoist`), one set of touching
sail pieces (`SailSet`) at a time: sails hung from something above them
(`hangs`: a yard, or a hull or rig piece over their top) roll up, their top
staying where they hang; other sails roll down, their foot staying on what
they stand on. Either way they gather to a stub of 12 % of their height and
are never stretched. Parts are stand-in boxes so no catalog is needed.
-}

import Dict
import Expect
import I18n exposing (Language(..))
import LDraw.Document as Document exposing (Document)
import LDraw.Parser as Parser
import LDraw.Resolve exposing (PartCache, PartStatus(..))
import LDraw.Types exposing (LDrawLine)
import Math.Matrix4 as Mat4
import Math.Vector3 as Vec3
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Ingest as Ingest
import Sails.NpcShips as NpcShips
import Sails.ShipMesh as ShipMesh exposing (SailSet, ShipMesh)
import Test exposing (Test, describe, test)


{-| An axis-aligned box from (x0, y0, z0) to (x1, y1, z1), in the part's
LDraw units (-Y up), as six quads.
-}
box : ( Float, Float, Float ) -> ( Float, Float, Float ) -> List LDrawLine
box ( x0, y0, z0 ) ( x1, y1, z1 ) =
    let
        pt ( x, y, z ) =
            String.join " " (List.map String.fromFloat [ x, y, z ])

        quad a b c d =
            "4 16 " ++ String.join " " (List.map pt [ a, b, c, d ])
    in
    Parser.parseFile
        (String.join "\n"
            [ quad ( x0, y0, z0 ) ( x1, y0, z0 ) ( x1, y0, z1 ) ( x0, y0, z1 )
            , quad ( x0, y1, z0 ) ( x1, y1, z0 ) ( x1, y1, z1 ) ( x0, y1, z1 )
            , quad ( x0, y0, z0 ) ( x1, y0, z0 ) ( x1, y1, z0 ) ( x0, y1, z0 )
            , quad ( x0, y0, z1 ) ( x1, y0, z1 ) ( x1, y1, z1 ) ( x0, y1, z1 )
            , quad ( x0, y0, z0 ) ( x0, y0, z1 ) ( x0, y1, z1 ) ( x0, y1, z0 )
            , quad ( x1, y0, z0 ) ( x1, y0, z1 ) ( x1, y1, z1 ) ( x1, y1, z0 )
            ]
        )


{-| Stand-in parts: a 2 x 4 brick and plate, a 1 x 3 brick, an antenna mast
(4 bricks tall, its origin at its foot) and a flag hung from its origin.
-}
cache : PartCache
cache =
    Dict.fromList
        [ ( "3001.dat", Loaded (box ( -20, 0, -40 ) ( 20, 24, 40 )) )
        , ( "3020.dat", Loaded (box ( -20, 0, -40 ) ( 20, 8, 40 )) )
        , ( "3622.dat", Loaded (box ( -30, 0, -10 ) ( 30, 24, 10 )) )
        , ( "3957a.dat", Loaded (box ( -4, -96, -4 ) ( 4, 0, 4 )) )
        , ( "2335.dat", Loaded (box ( 0, 0, -2 ) ( 40, 32, 2 )) )
        , ( "3021.dat", Loaded (box ( -30, 0, -20 ) ( 30, 8, 20 )) )
        ]


{-| A one-brick hull with a plate deck (its top at 8 LDU, Y-up), a mast on
the deck and the given rig.
-}
ship : List String -> Document
ship rig =
    Document.parse
        (String.join "\n"
            ([ "0 FILE test.ldr"
             , "1 70 0 0 0 1 0 0 0 1 0 0 0 1 3001.dat"
             , "1 70 0 -8 0 1 0 0 0 1 0 0 0 1 3020.dat"
             , "1 0 0 -8 0 1 0 0 0 1 0 0 0 1 3957a.dat"
             ]
                ++ rig
            )
        )


meshOf : Document -> ShipMesh
meshOf doc =
    ShipMesh.build (Ingest.sailRule (Document.flattenedPlacements doc)) doc cache


{-| A race on the default course with the default boat, sailing at once.
-}
fresh : SailModel
fresh =
    Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing Nothing { available = False, enabled = False } 800 600


{-| Press a key `n` times (S lowers the sail a level, W raises it).
-}
press : Int -> String -> SailModel -> SailModel
press n code m =
    List.foldl (\_ x -> Tuple.first (Sail.update (KeyDown code) x)) m (List.range 1 n)


{-| Sail on for 5 s, long enough for the sail to ease to the level set.
-}
settle : SailModel -> SailModel
settle m =
    List.foldl (\_ x -> Tuple.first (Sail.update (Tick (1000 / 60)) x)) m (List.range 1 300)


{-| Lowest and highest point (Y-up LDU) of a set of sails as drawn at a sail
setting.
-}
drawnSet : SailSet -> Float -> ( Float, Float )
drawnSet set sail =
    let
        ys =
            set.scene.surface
                |> List.concatMap (\( a, b, c ) -> [ a, b, c ])
                |> List.map (\v -> Vec3.getY (Mat4.transform (ShipMesh.sailHoist set sail) v.position))
    in
    ( List.minimum ys |> Maybe.withDefault 0, List.maximum ys |> Maybe.withDefault 0 )


{-| The one set of sails of a rig whose sail pieces all touch (a default
set that fails the tests when there is not exactly one).
-}
onlySet : ShipMesh -> SailSet
onlySet mesh =
    case mesh.sailSets of
        [ set ] ->
            set

        _ ->
            { scene = mesh.sails, foot = -1000, low = -1000, top = -1000, hangs = True }


deckTop : Float
deckTop =
    8


{-| Nothing above the sails to hang them from, so they roll down: the foot
stays on what they stand on (`sailFoot`) and the cloth gathers down to it,
the top coming down to 12 % of its height above the foot at Down. Nothing is
stretched.
-}
rollsDownToFoot : String -> ShipMesh -> Float -> Test
rollsDownToFoot name mesh foot =
    test name <|
        \_ ->
            let
                set =
                    onlySet mesh

                drawnSails _ =
                    drawnSet set

                ( fullLow, fullTop ) =
                    drawnSails mesh 1

                ( reefLow, reefTop ) =
                    drawnSails mesh 0.65

                ( downLow, downTop ) =
                    drawnSails mesh 0
            in
            Expect.all
                [ \_ -> Expect.equal 1 (List.length mesh.sailSets)
                , \_ -> Expect.equal False set.hangs
                , \_ -> Expect.within (Expect.Absolute 0.01) foot set.foot
                , \_ -> Expect.within (Expect.Absolute 0.01) set.low fullLow
                , \_ -> Expect.within (Expect.Absolute 0.01) set.top fullTop
                , \_ -> Expect.lessThan fullTop reefTop
                , \_ -> Expect.lessThan reefTop downTop
                , \_ -> Expect.atMost fullLow reefLow
                , \_ -> Expect.atMost reefLow downLow
                , \_ -> Expect.atLeast foot downLow
                , \_ -> Expect.within (Expect.Absolute 0.01) (foot + 0.12 * (fullTop - foot)) downTop
                , \_ -> Expect.within (Expect.Absolute 0.01) (foot + 0.12 * (fullLow - foot)) downLow
                , \_ -> Expect.atLeast (downTop - downLow - 0.01) (fullTop - fullLow)
                ]
                ()


suite : Test
suite =
    describe "Lowering the sails"
        [ rollsDownToFoot "white 1 x 3 sails stacked on the deck, nothing above, roll down onto the deck"
            (meshOf (ship [ "1 15 30 -32 0 1 0 0 0 1 0 0 0 1 3622.dat", "1 15 30 -56 0 1 0 0 0 1 0 0 0 1 3622.dat" ]))
            deckTop
        , rollsDownToFoot "a flag at the mast top, nothing above it, rolls down toward the deck"
            (meshOf (ship [ "1 15 0 -104 0 1 0 0 0 1 0 0 0 1 2335.dat" ]))
            deckTop
        , test "S rolls the drawn sail down towards the deck and W raises it back to the masthead" <|
            \_ ->
                let
                    -- The default boat's rig: a flag hung at the mast top.
                    mesh =
                        meshOf (ship [ "1 15 0 -104 0 1 0 0 0 1 0 0 0 1 2335.dat" ])

                    set =
                        onlySet mesh

                    drawnOf m =
                        drawnSet set m.state.sail

                    topOf m =
                        Tuple.second (drawnOf m)

                    heightOf m =
                        Tuple.second (drawnOf m) - Tuple.first (drawnOf m)

                    fullHeight =
                        set.top - set.low

                    full =
                        settle fresh

                    lowered =
                        settle (press 3 "KeyS" full)

                    raised =
                        settle (press 3 "KeyW" lowered)
                in
                Expect.all
                    [ \_ -> Expect.equal ( 3, 0, 3 ) ( full.sailLevel, lowered.sailLevel, raised.sailLevel )
                    , \_ -> Expect.equal False set.hangs
                    , \_ -> Expect.within (Expect.Absolute 0.5) set.top (topOf full)
                    , \_ -> Expect.within (Expect.Absolute 0.5) fullHeight (heightOf full)
                    , \_ -> Expect.lessThan (topOf full - 20) (topOf lowered)
                    , \_ -> Expect.atLeast set.foot (Tuple.first (drawnOf lowered))
                    , \_ -> Expect.lessThan (heightOf full - 20) (heightOf lowered)
                    , \_ -> Expect.greaterThan (topOf lowered + 20) (topOf raised)
                    , \_ -> Expect.greaterThan (heightOf lowered + 20) (heightOf raised)
                    , \_ -> Expect.within (Expect.Absolute 0.5) set.top (topOf raised)
                    , \_ -> Expect.within (Expect.Absolute 0.5) fullHeight (heightOf raised)
                    ]
                    ()
        , test "the frigate's square sails each roll up to their own yard, not to the mast tops" <|
            \_ ->
                let
                    doc =
                        Document.parse NpcShips.frigate

                    boxes =
                        Document.flattenedPlacements doc
                            |> List.map (\p -> ( p.part, Loaded (box ( -10, 0, -10 ) ( 10, 24, 10 )) ))
                            |> Dict.fromList

                    mesh =
                        ShipMesh.build (Ingest.sailRule (Document.flattenedPlacements doc)) doc boxes

                    -- Five stacks of white sails (fore and main course and
                    -- topsail, mizzen course), each hung from its own 3021
                    -- yard, and the three flags at the mast tops.
                    ( hanging, standing ) =
                        List.partition .hangs mesh.sailSets

                    -- The flags' tops, the mast tops (where every sail used to
                    -- roll up to).
                    lowestMastTop =
                        standing |> List.map .top |> List.minimum |> Maybe.withDefault 0

                    rollsUpToOwnTop set =
                        let
                            ( fullLow, fullTop ) =
                                drawnSet set 1

                            ( downLow, downTop ) =
                                drawnSet set 0
                        in
                        Expect.all
                            [ \_ -> Expect.within (Expect.Absolute 0.01) set.low fullLow
                            , \_ -> Expect.within (Expect.Absolute 0.01) set.top fullTop
                            , \_ -> Expect.within (Expect.Absolute 0.01) set.top downTop
                            , \_ -> Expect.within (Expect.Absolute 0.01) (set.top - 0.12 * (set.top - set.low)) downLow
                            , \_ -> Expect.atLeast (downTop - downLow - 0.01) (fullTop - fullLow)
                            ]
                            ()
                in
                Expect.all
                    ([ \_ -> Expect.equal ( 5, 3 ) ( List.length hanging, List.length standing )
                     , \_ -> Expect.equal 3 (List.length (List.filter (\set -> set.top < lowestMastTop - 80) hanging))
                     ]
                        ++ List.map always (List.map rollsUpToOwnTop hanging)
                    )
                    ()
        , test "white sails hung from a brown 2 x 3 plate on the mast roll up to that plate, not to the flag at the mast top" <|
            \_ ->
                let
                    -- The mast (deck top 8 to 104, Y-up) carries a brown 3021
                    -- plate (104 to 112) on top as a yard; two white 1 x 3
                    -- bricks hang under the plate beside the mast (56 to 104),
                    -- and a pole on the plate carries a flag at the masthead
                    -- (176 to 208).
                    mesh =
                        meshOf
                            (ship
                                [ "1 70 0 -112 0 1 0 0 0 1 0 0 0 1 3021.dat"
                                , "1 15 30 -104 20 1 0 0 0 1 0 0 0 1 3622.dat"
                                , "1 15 30 -80 20 1 0 0 0 1 0 0 0 1 3622.dat"
                                , "1 0 0 -112 0 1 0 0 0 1 0 0 0 1 3957a.dat"
                                , "1 4 0 -208 0 1 0 0 0 1 0 0 0 1 2335.dat"
                                ]
                            )

                    plateBottom =
                        104

                    mastTop =
                        208

                    ( hanging, standing ) =
                        List.partition .hangs mesh.sailSets

                    downOf sets =
                        List.map (\set -> drawnSet set 0) sets
                in
                Expect.all
                    [ \_ -> Expect.equal ( 1, 1 ) ( List.length hanging, List.length standing )
                    , \_ -> List.map (.top >> round) hanging |> Expect.equal [ plateBottom ]
                    , \_ -> List.map (Tuple.second >> round) (downOf hanging) |> Expect.equal [ plateBottom ]
                    , \_ -> List.map (Tuple.first >> (\y -> round (y * 100))) (downOf hanging) |> Expect.equal [ round ((plateBottom - 0.12 * (plateBottom - 56)) * 100) ]
                    , \_ -> List.map (Tuple.second >> round) (downOf hanging) |> List.all (\y -> y < mastTop) |> Expect.equal True
                    , \_ -> List.map (.top >> round) standing |> Expect.equal [ mastTop ]
                    , \_ -> List.map (.foot >> round) standing |> Expect.equal [ 112 ]
                    ]
                    ()
        ]
