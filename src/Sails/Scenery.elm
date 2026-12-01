module Sails.Scenery exposing
    ( Piece
    , all
    , blueCoatStandard
    , chest
    , fort
    , isScenery
    , key
    , metersPerLdu
    , palmTree
    , pier
    , pirateFlag
    , pirateStandard
    , redCoatStandard
    , reef
    , seaArch
    , seabird
    , wreck
    )

{-| The brick-built scenery of the treasure islands: a harbour pier, a sea
arch and the pirates' treasure chest, and the palm tree, the fort's
watchtower, the coral reefs, the pirate wreck and the pirate flags on the
finish gate around them. The towns' houses and the islands' trees are in
`Sails.IslandDecor`.

Like the boats in `Sails.Boats`, every piece is a real brick model: the
LDraw text lists the catalog bricks, plates, slopes and round bricks it is
built from, `Main` fetches the parts through the part resolver and
`Sails.ShipMesh.buildScenery` turns them into geometry. Each model stands
on LDraw y = 0 (the ground) with its front towards LDraw -Z, which faces
out from the island when drawn.

The palms, the fort, the reefs, the wreck and the pirate flags are plain
LDraw text for `Game.BrickProps` instead (see `Sails.Render.propSources`):
they are drawn many times, fitted to the size they are drawn at, and are
decoration only, with nothing for the boats to bump into.

-}

import Game.BrickModels as BrickModels
import Math.Matrix4 as Mat4 exposing (Mat4)
import Math.Vector3 exposing (Vec3, vec3)


{-| A scenery model: its name and LDraw text.
-}
type alias Piece =
    { name : String
    , ldraw : String
    }


{-| The one scale of everything built on the islands (houses, trees,
landmarks): 0.035 m per LDU, so a stud is 0.7 m apart (20 LDU) and a brick
0.84 m tall (24 LDU). A three-brick house with its roof stands about 4 m
tall and a catalog pine about 5 m.
-}
metersPerLdu : Float
metersPerLdu =
    0.035


all : List Piece
all =
    [ pier, chest, seaArch ]


{-| Key of a piece in `Main`'s documents and meshes, apart from the boats.
-}
key : Piece -> String
key piece =
    "scenery:" ++ piece.name


isScenery : String -> Bool
isScenery name =
    String.startsWith "scenery:" name


upright : String
upright =
    "1 0 0 0 1 0 0 0 1"


alongZ : String
alongZ =
    "0 0 1 0 1 0 -1 0 0"


line : Int -> ( Float, Float, Float ) -> String -> String -> String
line colour ( x, y, z ) matrix part =
    String.join " "
        [ "1"
        , String.fromInt colour
        , String.fromFloat x
        , String.fromFloat y
        , String.fromFloat z
        , matrix
        , part
        ]


{-| A wooden harbour pier, four studs wide, with round brick pilings, mooring bollards,
and dock lanterns. Runs from the shore out along -Z.
-}
pier : Piece
pier =
    let
        deckY =
            -48

        post ( x, z ) =
            [ line 72 ( x, -48, z ) upright "3062b.dat"
            , line 72 ( x, -24, z ) upright "3062b.dat"
            ]

        posts =
            [ ( -30, -30 )
            , ( 30, -30 )
            , ( -30, -90 )
            , ( 30, -90 )
            , ( -30, -150 )
            , ( 30, -150 )
            , ( -30, -210 )
            , ( 30, -210 )
            , ( -30, -270 )
            , ( 30, -270 )
            ]

        deckPlates =
            List.concatMap
                (\z ->
                    [ line 70 ( -20, deckY - 8, z ) alongZ "3034.dat"
                    , line 70 ( 20, deckY - 8, z ) alongZ "3034.dat"
                    ]
                )
                [ -80, -240 ]
    in
    { name = "pier"
    , ldraw =
        String.join "\n"
            ([ "0 FILE pier.ldr"
             , "0 Name: Brick Sails harbour pier"
             , "0 Author: Brick Sails"
             , "0 BFC CERTIFY CCW"
             , "0 // Main walkway deck (4 studs wide, 16 studs long)"
             ]
                ++ deckPlates
                ++ [ "0 // Submerged pilings (reach 1.4m down below waterline, clear of wave troughs)" ]
                ++ List.concatMap post posts
                ++ [ "0 // Mooring bollards"
                   , line 0 ( -30, deckY - 32, -30 ) upright "3062b.dat"
                   , line 0 ( 30, deckY - 32, -30 ) upright "3062b.dat"
                   , line 0 ( -30, deckY - 32, -150 ) upright "3062b.dat"
                   , line 0 ( 30, deckY - 32, -150 ) upright "3062b.dat"
                   , line 0 ( -30, deckY - 32, -270 ) upright "3062b.dat"
                   , line 0 ( 30, deckY - 32, -270 ) upright "3062b.dat"
                   , "0 // Dock lanterns"
                   , line 0 ( -30, deckY - 32, -210 ) upright "3062b.dat"
                   , line 14 ( -30, deckY - 40, -210 ) upright "6141.dat"
                   , line 0 ( 30, deckY - 32, -210 ) upright "3062b.dat"
                   , line 14 ( 30, deckY - 40, -210 ) upright "6141.dat"
                   ]
            )
    }


{-| A natural wave-carved stone arch standing in the sea: two grey stone pillars
anchored in the water, bridged by a stone arch span with sea spray corbels and
guano-topped rock peaks.
-}
seaArch : Piece
seaArch =
    let
        layerY k =
            -24 * toFloat (k + 1)

        leftPillar =
            List.range 0 4
                |> List.concatMap
                    (\k ->
                        [ line 72 ( -80, layerY k, -20 ) upright "3001.dat"
                        , line 72 ( -80, layerY k, 20 ) upright "3001.dat"
                        ]
                    )

        rightPillar =
            List.range 0 4
                |> List.concatMap
                    (\k ->
                        [ line 72 ( 80, layerY k, -20 ) upright "3001.dat"
                        , line 72 ( 80, layerY k, 20 ) upright "3001.dat"
                        ]
                    )

        span =
            [ line 71 ( 0, -128, 0 ) upright "3034.dat"
            , line 71 ( 0, -136, 0 ) upright "3020.dat"
            ]

        peaks =
            [ line 72 ( -60, -152, 0 ) upright "3003.dat"
            , line 72 ( 60, -152, 0 ) upright "3003.dat"
            ]
    in
    { name = "seaArch"
    , ldraw =
        String.join "\n"
            ([ "0 FILE seaArch.ldr"
             , "0 Name: Brick Sails coastal sea arch"
             , "0 Author: Brick Sails"
             , "0 BFC CERTIFY CCW"
             , "0 // Pillars"
             ]
                ++ leftPillar
                ++ rightPillar
                ++ [ "0 // Arch span" ]
                ++ span
                ++ [ "0 // Peaks" ]
                ++ peaks
            )
    }


{-| The pirates' chest: a reddish-brown 2 x 4 box with a gold band and
lock, heaped with gold coins, and a black flag on a pole beside it.
-}
chest : Piece
chest =
    { name = "chest"
    , ldraw =
        String.join "\n"
            [ "0 FILE chest.ldr"
            , "0 Name: Brick Sails treasure chest"
            , "0 Author: Brick Sails"
            , "0 BFC CERTIFY CCW"
            , "0 // Box, band and lid"
            , line 70 ( 0, -24, 0 ) upright "3001.dat"
            , line 14 ( 0, -32, 0 ) upright "3020.dat"
            , line 70 ( 0, -56, 0 ) upright "3001.dat"
            , "0 // Gold"
            , line 14 ( -30, -64, -10 ) upright "6141.dat"
            , line 14 ( -10, -64, 10 ) upright "6141.dat"
            , line 14 ( 10, -64, -10 ) upright "6141.dat"
            , line 14 ( 30, -64, 10 ) upright "6141.dat"
            , line 14 ( -10, -72, 10 ) upright "6141.dat"
            , line 14 ( 10, -72, -10 ) upright "6141.dat"
            , line 14 ( 10, -80, -10 ) upright "6141.dat"
            , "0 // Pirate flag"
            , line 0 ( 70, -24, 10 ) upright "3062b.dat"
            , line 0 ( 70, -32, 10 ) upright "3957a.dat"
            , line 0 ( 70, -108, 10 ) upright "2335.dat"
            ]
    }


{-| A palm tree: a 2 x 2 round plate base with a 1 x 2 hinged trunk leaning
12 degrees, alternating 1 x 1 cones and round bricks up to a four-stud crown
holding three dark-tan round-plate coconuts, two staggered tiers of four
bar-and-clip `2423.dat` palm fronds (in LDraw colour 16 for seasonal tinting),
and a three-leaf shoot on top.
-}
palmTree : String
palmTree =
    let
        xAxis : Vec3
        xAxis =
            vec3 1 0 0

        yAxis : Vec3
        yAxis =
            vec3 0 1 0

        zAxis : Vec3
        zAxis =
            vec3 0 0 1

        num : Float -> String
        num v =
            let
                r =
                    toFloat (round (v * 1000)) / 1000
            in
            if r == 0 then
                "0"

            else
                String.fromFloat r

        ldrawLine : Int -> Mat4 -> String -> String
        ldrawLine colour mat part =
            let
                m =
                    Mat4.toRecord mat
            in
            String.join " "
                ("1"
                    :: String.fromInt colour
                    :: List.map num [ m.m14, m.m24, m.m34, m.m11, m.m12, m.m13, m.m21, m.m22, m.m23, m.m31, m.m32, m.m33 ]
                    ++ [ part ]
                )

        at : ( Float, Float, Float ) -> Mat4
        at ( x, y, z ) =
            Mat4.makeTranslate3 x y z

        -- Hinge pivot at (0, -22, -10) tilts the trunk 12 degrees toward +Z.
        leanM : Mat4
        leanM =
            Mat4.makeTranslate3 0 -22 -10
                |> Mat4.rotate (degrees 12) xAxis
                |> Mat4.translate3 0 22 10

        tilted : Mat4 -> Mat4
        tilted m =
            Mat4.mul leanM m

        frond : ( Float, Float, Float ) -> Float -> Float -> List String
        frond ( x, y, z ) yawDeg droopDeg =
            let
                barM =
                    tilted (Mat4.makeTranslate3 x y z |> Mat4.rotate (degrees yawDeg) yAxis)

                clipM =
                    barM
                        |> Mat4.translate3 22 2 0
                        |> Mat4.rotate (degrees 90) yAxis
                        |> Mat4.rotate (degrees droopDeg) xAxis
                        |> Mat4.translate3 0 -2 20

                leafM =
                    clipM |> Mat4.rotate (degrees 180) yAxis
            in
            [ ldrawLine 16 barM "32828.dat"
            , ldrawLine 16 clipM "61252.dat"
            , ldrawLine 16 leafM "2423.dat"
            ]
    in
    String.join "\n"
        ([ "0 Palm tree"
         , "0 Name: Brick Sails palm tree"
         , "0 // Base and hinge"
         , ldrawLine 70 (at ( 0, -8, 0 )) "4032b.dat"
         , ldrawLine 70 (at ( 0, -16, 10 )) "3023.dat"
         , ldrawLine 70 (at ( 0, -32, -10 )) "3937.dat"
         , "0 // Leaning trunk"
         , ldrawLine 70 (tilted (at ( 0, -32, -10 ))) "3938.dat"
         , ldrawLine 70 (tilted (at ( 0, -40, -10 ))) "15573.dat"
         , ldrawLine 70 (tilted (at ( 0, -64, -10 ))) "59900.dat"
         , ldrawLine 70 (tilted (at ( 0, -88, -10 ))) "3062b.dat"
         , ldrawLine 70 (tilted (at ( 0, -112, -10 ))) "59900.dat"
         , ldrawLine 70 (tilted (at ( 0, -136, -10 ))) "4733.dat"
         , "0 // Coconuts"
         , ldrawLine 28 (tilted (at ( 18, -126, -10 ) |> Mat4.rotate (degrees 90) zAxis)) "6141.dat"
         , ldrawLine 28 (tilted (at ( -18, -126, -10 ) |> Mat4.rotate (degrees -90) zAxis)) "6141.dat"
         , ldrawLine 28 (tilted (at ( 0, -126, 8 ) |> Mat4.rotate (degrees -90) xAxis)) "6141.dat"
         , "0 // Lower fronds"
         , ldrawLine 16 (tilted (at ( 0, -144, -10 ))) "3022.dat"
         ]
            ++ frond ( 10, -152, -20 ) 45 28
            ++ frond ( -10, -152, -20 ) 135 28
            ++ frond ( -10, -152, 0 ) 225 28
            ++ frond ( 10, -152, 0 ) 315 28
            ++ [ "0 // Upper fronds and crown"
               , ldrawLine 16 (tilted (at ( 0, -160, -10 ))) "3022.dat"
               ]
            ++ frond ( 10, -168, -20 ) 90 10
            ++ frond ( 10, -168, 0 ) 0 10
            ++ frond ( -10, -168, 0 ) 270 10
            ++ frond ( -10, -168, -20 ) 180 10
            ++ [ ldrawLine 16 (tilted (at ( 0, -176, -10 ))) "18674.dat"
               , ldrawLine 16 (tilted (at ( 0, -184, -10 ))) "32607.dat"
               ]
        )


{-| The fort on the first island: a stone keep of 2 x 4 bricks with a
wooden gate and battlements, a pirate flag on one corner, and a watchtower of
grey 2 x 2 bricks carrying a lookout platform with a torch of trans-yellow
round bricks, where `Sails.Render` lights its sweeping beam.
-}
fort : String
fort =
    let
        layerY k =
            -24 * toFloat (k + 1)

        stone k =
            if modBy 2 k == 0 then
                72

            else
                71

        keep =
            List.range 0 1
                |> List.concatMap
                    (\k ->
                        [ line 72 ( 0, layerY k, -20 ) upright "3001.dat"
                        , line 72 ( 0, layerY k, 20 ) upright "3001.dat"
                        ]
                    )

        tower =
            List.range 2 6
                |> List.map (\k -> line (stone k) ( 0, layerY k, 0 ) upright "3003.dat")

        top =
            layerY 6
    in
    String.join "\n"
        ([ "0 FILE fort.ldr"
         , "0 Name: Brick Sails fort and watchtower"
         , "0 Author: Brick Sails"
         , "0 BFC CERTIFY CCW"
         , "0 // Keep, gate and battlements"
         ]
            ++ keep
            ++ [ line 70 ( 0, layerY 0, -50 ) upright "3004.dat"
               , line 71 ( -30, layerY 2, -30 ) upright "3005.dat"
               , line 71 ( 30, layerY 2, -30 ) upright "3005.dat"
               , line 71 ( -30, layerY 2, 30 ) upright "3005.dat"
               , "0 // Pirate flag"
               , line 0 ( 30, layerY 2, 30 ) upright "3062b.dat"
               , line 0 ( 30, layerY 2 - 8, 30 ) upright "3957a.dat"
               , line 0 ( 30, layerY 2 - 84, 30 ) upright "2335.dat"
               , "0 // Watchtower"
               ]
            ++ tower
            ++ [ "0 // Lookout platform and torch"
               , line 70 ( 0, top - 8, 0 ) upright "3020.dat"
               , line 70 ( 0, top - 8, 0 ) alongZ "3020.dat"
               , line 71 ( -30, top - 32, 0 ) upright "3005.dat"
               , line 71 ( 30, top - 32, 0 ) upright "3005.dat"
               , line 71 ( 0, top - 32, -30 ) upright "3005.dat"
               , line 71 ( 0, top - 32, 30 ) upright "3005.dat"
               , line 70 ( 0, top - 32, 0 ) upright "3062b.dat"
               , line 46 ( 0, top - 56, 0 ) upright "3062b.dat"
               , line 46 ( 0, top - 80, 0 ) upright "4589.dat"
               ]
        )


{-| A coral reef breaking the surface: grey rocks of a 2 x 4 brick, a 2 x 2
brick and a slope, with coral, pink and yellow round bricks and a green weed
on top.
-}
reef : String
reef =
    String.join "\n"
        [ "0 FILE reef.ldr"
        , "0 Name: Brick Sails coral reef"
        , "0 Author: Brick Sails"
        , "0 BFC CERTIFY CCW"
        , "0 // Rocks"
        , line 72 ( 0, -24, 0 ) upright "3001.dat"
        , line 71 ( -60, -24, 20 ) upright "3003.dat"
        , line 71 ( 60, -24, -20 ) upright "3039.dat"
        , "0 // Coral and weed"
        , line 353 ( -30, -48, -10 ) upright "3062b.dat"
        , line 353 ( -30, -72, -10 ) upright "3062b.dat"
        , line 13 ( 10, -48, 10 ) upright "3062b.dat"
        , line 14 ( 30, -32, -10 ) upright "6141.dat"
        , line 14 ( -10, -32, -10 ) upright "6141.dat"
        , line 2 ( -60, -48, 20 ) upright "3005.dat"
        , line 10 ( -60, -72, 20 ) upright "3005.dat"
        ]


{-| A pirate wreck run aground: a broken reddish-brown hull with its bow
slope and a split deck of planks, a mast leaning over with a black flag, a
loose barrel and a little spilt gold.
-}
wreck : String
wreck =
    let
        leaning =
            "0.9397 -0.342 0 0.342 0.9397 0 0 0 1"
    in
    String.join "\n"
        [ "0 FILE wreck.ldr"
        , "0 Name: Brick Sails pirate wreck"
        , "0 Author: Brick Sails"
        , "0 BFC CERTIFY CCW"
        , "0 // Hull"
        , line 70 ( -20, -24, -20 ) alongZ "3001.dat"
        , line 70 ( 20, -24, -20 ) alongZ "3001.dat"
        , line 70 ( -20, -24, 60 ) alongZ "3001.dat"
        , line 70 ( 20, -24, 60 ) alongZ "3001.dat"
        , line 70 ( -20, -48, 60 ) alongZ "3001.dat"
        , line 70 ( 20, -48, 60 ) alongZ "3001.dat"
        , line 70 ( 0, -48, -40 ) upright "3037.dat"
        , "0 // Deck"
        , line 28 ( -10, -56, 60 ) alongZ "3460.dat"
        , line 28 ( 10, -56, 60 ) alongZ "3460.dat"
        , "0 // Mast and flag"
        , line 70 ( 0, -80, 60 ) upright "3062b.dat"
        , line 0 ( 0, -88, 60 ) leaning "3957a.dat"
        , line 0 ( 26, -159.4, 60 ) leaning "2335.dat"
        , "0 // Barrel and gold"
        , line 70 ( 70, -24, 0 ) upright "2489.dat"
        , line 14 ( -10, -64, 100 ) upright "6141.dat"
        , line 14 ( 10, -64, 110 ) upright "6141.dat"
        ]


{-| A pirate flag for the finish gate: a black flag on an antenna mast over
a post of reddish-brown round bricks.
-}
pirateFlag : String
pirateFlag =
    String.join "\n"
        [ "0 FILE pirate-flag.ldr"
        , "0 Name: Brick Sails pirate flag"
        , "0 Author: Brick Sails"
        , "0 BFC CERTIFY CCW"
        , line 70 ( 0, -24, 0 ) upright "3062b.dat"
        , line 70 ( 0, -48, 0 ) upright "3062b.dat"
        , line 0 ( 0, -56, 0 ) upright "3957a.dat"
        , line 0 ( 0, -132, 0 ) upright "2335.dat"
        ]


{-| The Pirates' faction standard for citadel piers: a black and red post
ringed with gold studs, flying a black skull flag on an antenna mast.
-}
pirateStandard : String
pirateStandard =
    String.join "\n"
        [ "0 FILE pirate-standard.ldr"
        , "0 Name: Brick Sails pirate faction standard"
        , "0 Author: Brick Sails"
        , "0 BFC CERTIFY CCW"
        , line 14 ( 0, -8, 0 ) upright "6141.dat"
        , line 0 ( 0, -32, 0 ) upright "3062b.dat"
        , line 14 ( 0, -40, 0 ) upright "6141.dat"
        , line 4 ( 0, -64, 0 ) upright "3062b.dat"
        , line 14 ( 0, -72, 0 ) upright "6141.dat"
        , line 0 ( 0, -80, 0 ) upright "3957a.dat"
        , line 0 ( 0, -156, 0 ) upright "2335.dat"
        , line 14 ( 0, -180, 0 ) upright "6141.dat"
        ]


{-| The BlueCoats' imperial faction standard for citadel piers: an alternating
blue and white post topped with an azure blue imperial flag and a golden cone finial.
-}
blueCoatStandard : String
blueCoatStandard =
    String.join "\n"
        [ "0 FILE bluecoat-standard.ldr"
        , "0 Name: Brick Sails bluecoat faction standard"
        , "0 Author: Brick Sails"
        , "0 BFC CERTIFY CCW"
        , line 1 ( 0, -24, 0 ) upright "3062b.dat"
        , line 15 ( 0, -32, 0 ) upright "6141.dat"
        , line 15 ( 0, -56, 0 ) upright "3062b.dat"
        , line 1 ( 0, -64, 0 ) upright "6141.dat"
        , line 15 ( 0, -72, 0 ) upright "3957a.dat"
        , line 1 ( 0, -148, 0 ) upright "2335.dat"
        , line 14 ( 0, -168, 0 ) upright "6141.dat"
        , line 14 ( 0, -192, 0 ) upright "4589.dat"
        ]


{-| The RedCoats' royal faction standard for citadel piers: an alternating
red and white post carrying a royal red flag, crowned with a brass lantern.
-}
redCoatStandard : String
redCoatStandard =
    String.join "\n"
        [ "0 FILE redcoat-standard.ldr"
        , "0 Name: Brick Sails redcoat faction standard"
        , "0 Author: Brick Sails"
        , "0 BFC CERTIFY CCW"
        , line 4 ( 0, -24, 0 ) upright "3062b.dat"
        , line 15 ( 0, -32, 0 ) upright "6141.dat"
        , line 15 ( 0, -56, 0 ) upright "3062b.dat"
        , line 4 ( 0, -64, 0 ) upright "6141.dat"
        , line 4 ( 0, -72, 0 ) upright "3957a.dat"
        , line 4 ( 0, -148, 0 ) upright "2335.dat"
        , line 14 ( 0, -168, 0 ) upright "6141.dat"
        , line 46 ( 0, -192, 0 ) upright "3062b.dat"
        , line 14 ( 0, -216, 0 ) upright "4589.dat"
        ]


{-| A tiny brick-built seagull: white 1x1 plate body, yellow 1x1 round plate beak, and angled 1x1 wings.
-}
seabird : String
seabird =
    String.join "\n"
        [ "0 FILE seabird.ldr"
        , "0 Name: Brick Sails seabird"
        , "0 Author: Brick Sails"
        , "0 BFC CERTIFY CCW"
        , line 15 ( 0, 0, 0 ) upright "3024.dat"
        , line 14 ( 0, 0, -10 ) upright "6141.dat"
        , line 15 ( -10, 0, 0 ) upright "3024.dat"
        , line 15 ( 10, 0, 0 ) upright "3024.dat"
        ]
