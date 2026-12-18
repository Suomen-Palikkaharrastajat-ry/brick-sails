module Sails.Editor exposing
    ( Base
    , PartCategory
    , PartEntry
    , Swatch
    , baseIntact
    , baseOf
    , bases
    , brickCount
    , defaultColour
    , dropMatrix
    , firstShip
    , isBasePlacement
    , isFoundation
    , palette
    , partCategories
    , parts
    , plotBase
    , plotBaseFor
    , plotBoundsCheck
    , plotPalette
    , plotPartCategories
    , standsOnSomething
    )

{-| The rules of the ship editor (`Pages.Build`): its 8 colours, its fixed
parts list, the starter hulls a ship is built on, where a new part goes, and
the check that keeps the hull in one piece.

A ship starts from one of the starter hulls in `starters/sails/`
(`Sails.StarterBases`). Each is an `.mpd` whose main model holds a single
reference to the hull submodel (bow, deck and bottom), so `Studio.Core` selects
and moves the whole hull as one piece. The editor never ungroups it:
`baseIntact` is checked after every edit and an edit that breaks the hull
(ungroup, delete, cut, duplicate, regroup) is dropped. The game flattens the
submodel when it reads the ship (`Sails.Ingest`), so the build is checked
(`validateShip`), shared and sailed like any other loaded model.

-}

import Dict exposing (Dict)
import Game.DropPlacement as DropPlacement exposing (WorldPart)
import LDraw.Document as Document exposing (Document, Placement)
import Math.Matrix4 as Mat4 exposing (Mat4)
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Sails.StarterBases as StarterBases
import Set exposing (Set)



-- ── Colours ──────────────────────────────────────────────────────────────────


{-| A palette colour: its LDraw code and its English and Finnish names.
-}
type alias Swatch =
    { code : Int
    , nameEn : String
    , nameFi : String
    }


{-| The 9 colours of the ship editor: wood, canvas and paint (including white,
yellow, red and blue sails) that read on a hull.
-}
palette : List Swatch
palette =
    [ { code = 15, nameEn = "White", nameFi = "Valkoinen" }
    , { code = 19, nameEn = "Tan", nameFi = "Hiekka" }
    , { code = 70, nameEn = "Reddish Brown", nameFi = "Punaruskea" }
    , { code = 320, nameEn = "Dark Red", nameFi = "Tummanpunainen" }
    , { code = 4, nameEn = "Red", nameFi = "Punainen" }
    , { code = 25, nameEn = "Orange", nameFi = "Oranssi" }
    , { code = 14, nameEn = "Yellow", nameFi = "Keltainen" }
    , { code = 1, nameEn = "Blue", nameFi = "Sininen" }
    , { code = 0, nameEn = "Black", nameFi = "Musta" }
    ]


{-| Colour palette for island plot building: the ship editor colours plus green
for foliage, gardens, and roofs.
-}
plotPalette : List Swatch
plotPalette =
    palette
        ++ [ { code = 2, nameEn = "Green", nameFi = "Vihreä" } ]


{-| The colour new parts get until the player picks another: wood.
-}
defaultColour : Int
defaultColour =
    70



-- ── Parts ────────────────────────────────────────────────────────────────────


{-| A part of the editor's dock: its file and its English and Finnish names.
-}
type alias PartEntry =
    { file : String
    , nameEn : String
    , nameFi : String
    }


{-| A group of the parts list, as the full catalog of the editor shows it:
its English and Finnish title and its parts, in dock order.
-}
type alias PartCategory =
    { titleEn : String
    , titleFi : String
    , parts : List PartEntry
    }


{-| The parts of the ship editor in their groups: hull bricks, plates, hull
slopes, deck tiles, then masts, sails and fittings. `parts` is these groups
in order, so every part is in exactly one group.
-}
partCategories : List PartCategory
partCategories =
    [ { titleEn = "Hull bricks"
      , titleFi = "Runkopalikat"
      , parts =
            [ part "3005.dat" "Brick 1 x 1" "Palikka 1 x 1"
            , part "3004.dat" "Brick 1 x 2" "Palikka 1 x 2"
            , part "3622.dat" "Brick 1 x 3" "Palikka 1 x 3"
            , part "3010.dat" "Brick 1 x 4" "Palikka 1 x 4"
            , part "3009.dat" "Brick 1 x 6" "Palikka 1 x 6"
            , part "3008.dat" "Brick 1 x 8" "Palikka 1 x 8"
            , part "3003.dat" "Brick 2 x 2" "Palikka 2 x 2"
            , part "3002.dat" "Brick 2 x 3" "Palikka 2 x 3"
            , part "3001.dat" "Brick 2 x 4" "Palikka 2 x 4"
            , part "3062b.dat" "Round brick 1 x 1" "Pyöreä palikka 1 x 1"
            , part "3941.dat" "Round brick 2 x 2" "Pyöreä palikka 2 x 2"
            ]
      }
    , { titleEn = "Plates"
      , titleFi = "Levyt"
      , parts =
            [ part "3024.dat" "Plate 1 x 1" "Levy 1 x 1"
            , part "3023b.dat" "Plate 1 x 2" "Levy 1 x 2"
            , part "3623.dat" "Plate 1 x 3" "Levy 1 x 3"
            , part "3710.dat" "Plate 1 x 4" "Levy 1 x 4"
            , part "3666.dat" "Plate 1 x 6" "Levy 1 x 6"
            , part "3460.dat" "Plate 1 x 8" "Levy 1 x 8"
            , part "3022.dat" "Plate 2 x 2" "Levy 2 x 2"
            , part "3021.dat" "Plate 2 x 3" "Levy 2 x 3"
            , part "3020.dat" "Plate 2 x 4" "Levy 2 x 4"
            , part "3795.dat" "Plate 2 x 6" "Levy 2 x 6"
            , part "3034.dat" "Plate 2 x 8" "Levy 2 x 8"
            , part "3031.dat" "Plate 4 x 4" "Levy 4 x 4"
            , part "4032b.dat" "Round plate 2 x 2" "Pyöreä levy 2 x 2"
            ]
      }
    , { titleEn = "Hull slopes"
      , titleFi = "Runkoviisteet"
      , parts =
            [ part "3040b.dat" "Slope 45° 2 x 1" "Viiste 45° 2 x 1"
            , part "3039.dat" "Slope 45° 2 x 2" "Viiste 45° 2 x 2"
            , part "3298.dat" "Slope 33° 3 x 2" "Viiste 33° 3 x 2"
            , part "85984.dat" "Slope 1 x 2 (cheese)" "Viiste 1 x 2"
            , part "3665b.dat" "Inverted slope 2 x 1" "Käänteinen viiste 2 x 1"
            , part "3660b.dat" "Inverted slope 2 x 2" "Käänteinen viiste 2 x 2"
            , part "24201.dat" "Inverted curve 2 x 1" "Käänteinen kaari 2 x 1"
            , part "51739.dat" "Wing plate 2 x 4 (bow)" "Siipilevy 2 x 4 (keula)"
            ]
      }
    , { titleEn = "Deck tiles"
      , titleFi = "Kansilaatat"
      , parts =
            [ part "3070b.dat" "Tile 1 x 1" "Laatta 1 x 1"
            , part "3069b.dat" "Tile 1 x 2" "Laatta 1 x 2"
            , part "2431.dat" "Tile 1 x 4" "Laatta 1 x 4"
            , part "3068b.dat" "Tile 2 x 2" "Laatta 2 x 2"
            ]
      }
    , { titleEn = "Connectors and clips"
      , titleFi = "Liittimet ja klipsit"
      , parts =
            [ part "15712.dat" "Tile 1 x 1 with clip" "Laatta 1 x 1 klipsillä"
            , part "4081b.dat" "Plate 1 x 1 with clip light" "Levy 1 x 1 valoklipsillä"
            , part "4085c.dat" "Plate 1 x 1 with vertical clip" "Levy 1 x 1 pystyklipsillä"
            , part "61252.dat" "Plate 1 x 1 with horizontal clip" "Levy 1 x 1 vaakaklipsillä"
            , part "85861.dat" "Round plate 1 x 1 with open stud" "Pyöreä levy 1 x 1 avonastalla"
            , part "87580.dat" "Jumper plate 2 x 2" "Hyppääjälevy 2 x 2"
            , part "87087.dat" "Brick 1 x 1 with stud on side" "Palikka 1 x 1 sivunastalla"
            ]
      }
    , { titleEn = "Masts, sails and fittings"
      , titleFi = "Mastot, purjeet ja varusteet"
      , parts =
            [ part "3957a.dat" "Mast (antenna 4H)" "Masto (antenni 4H)"
            , part "43888.dat" "Mast pillar 1 x 1 x 6" "Mastopylväs 1 x 1 x 6"
            , part "2335.dat" "Sail (flag 2 x 2)" "Purje (lippu 2 x 2)"
            , part "32828.dat" "Cannon" "Tykki"
            , part "3829c01.dat" "Ship's wheel" "Ruori"
            , part "92338-f1.dat" "Chain 5 links" "Ketju 5 lenkkiä"
            , part "4589.dat" "Cone 1 x 1" "Kartio 1 x 1"
            , part "6141.dat" "Round plate 1 x 1" "Pyöreä levy 1 x 1"
            ]
      }
    ]


{-| The fixed parts list of the ship editor, in dock order (the groups of
`partCategories`, one after another). Every part
has a hand-made `LDraw.Connectivity.knownCatalogPart` entry (so the editor can
put it on studs), and `Sails.Ingest.validateShip` still accepts any hull with
it added (`tests/EditorTest.elm`). `Sails.Ingest` reads the antenna as a mast,
the flag as a sail and the 1L bar with round plate as a cannon.
-}
parts : List PartEntry
parts =
    List.concatMap .parts partCategories


{-| The parts available in island plot building mode: curated architectural
categories using parts present in both `brick-catalog/data/curated-parts.json`
and `LDraw.Connectivity.knownCatalogPart`, excluding ship-only parts.
-}
plotPartCategories : List PartCategory
plotPartCategories =
    [ { titleEn = "Walls & Masonry"
      , titleFi = "Seinät ja muuraus"
      , parts =
            [ part "3005.dat" "Brick 1 x 1" "Palikka 1 x 1"
            , part "3004.dat" "Brick 1 x 2" "Palikka 1 x 2"
            , part "3003.dat" "Brick 2 x 2" "Palikka 2 x 2"
            , part "3002.dat" "Brick 2 x 3" "Palikka 2 x 3"
            , part "3001.dat" "Brick 2 x 4" "Palikka 2 x 4"
            , part "3010.dat" "Brick 1 x 4" "Palikka 1 x 4"
            , part "98283.dat" "Masonry brick 1 x 2" "Tiilipalikka 1 x 2"
            , part "30136.dat" "Log brick 1 x 2" "Hirsipalikka 1 x 2"
            , part "2877.dat" "Grille brick 1 x 2" "Ritiläpalikka 1 x 2"
            , part "4070.dat" "Headlight brick 1 x 1" "Ajovalopalikka 1 x 1"
            ]
      }
    , { titleEn = "Doors, Windows & Arches"
      , titleFi = "Ovet, ikkunat ja kaaret"
      , parts =
            [ part "60592.dat" "Window 1 x 2 x 2" "Ikkuna 1 x 2 x 2"
            , part "60593.dat" "Window 1 x 2 x 3" "Ikkuna 1 x 2 x 3"
            , part "60601.dat" "Window glass 1 x 2 x 2" "Ikkunalasi 1 x 2 x 2"
            , part "60602.dat" "Window glass 1 x 2 x 3" "Ikkunalasi 1 x 2 x 3"
            , part "87552.dat" "Panel 1 x 2 x 2" "Seinälevy 1 x 2 x 2"
            , part "4865b.dat" "Panel 1 x 2 x 1" "Seinälevy 1 x 2 x 1"
            , part "6182.dat" "Arch 1 x 4 x 2" "Kaari 1 x 4 x 2"
            , part "4490.dat" "Arch 1 x 3" "Kaari 1 x 3"
            , part "3659.dat" "Arch 1 x 4" "Kaari 1 x 4"
            ]
      }
    , { titleEn = "Roofs & Slopes"
      , titleFi = "Katot ja viisteet"
      , parts =
            [ part "3037.dat" "Slope 45° 2 x 4" "Viiste 45° 2 x 4"
            , part "3038.dat" "Slope 45° 2 x 3" "Viiste 45° 2 x 3"
            , part "3045.dat" "Corner slope 45° 2 x 2" "Kulmaviiste 45° 2 x 2"
            , part "3040b.dat" "Slope 45° 2 x 1" "Viiste 45° 2 x 1"
            , part "3039.dat" "Slope 45° 2 x 2" "Viiste 45° 2 x 2"
            , part "3298.dat" "Slope 33° 3 x 2" "Viiste 33° 3 x 2"
            , part "85984.dat" "Slope 1 x 2 (cheese)" "Viiste 1 x 2"
            ]
      }
    , { titleEn = "Plates, Tiles & Details"
      , titleFi = "Levyt, laatat ja yksityiskohdat"
      , parts =
            [ part "3024.dat" "Plate 1 x 1" "Levy 1 x 1"
            , part "3023b.dat" "Plate 1 x 2" "Levy 1 x 2"
            , part "3022.dat" "Plate 2 x 2" "Levy 2 x 2"
            , part "3021.dat" "Plate 2 x 3" "Levy 2 x 3"
            , part "3020.dat" "Plate 2 x 4" "Levy 2 x 4"
            , part "87079.dat" "Tile 2 x 4" "Laatta 2 x 4"
            , part "3068b.dat" "Tile 2 x 2" "Laatta 2 x 2"
            , part "98138.dat" "Round tile 1 x 1" "Pyöreä laatta 1 x 1"
            , part "3633.dat" "Fence 1 x 4 x 1" "Aita 1 x 4 x 1"
            , part "2489.dat" "Barrel 2 x 2" "Tynnyri 2 x 2"
            , part "3742.dat" "Flower" "Kukka"
            , part "32607.dat" "Plant leaves 1 x 1" "Kasvin lehdet 1 x 1"
            ]
      }
    ]


part : String -> String -> String -> PartEntry
part file nameEn nameFi =
    { file = file, nameEn = nameEn, nameFi = nameFi }



-- ── Bases ────────────────────────────────────────────────────────────────────


{-| A starter hull: its file stem (`narrow-racer`), names, the hull submodel
the main model references (`narrow-racer-base.ldr`), how many parts that
submodel holds, and the whole starter document.
-}
type alias Base =
    { id : String
    , nameEn : String
    , nameFi : String
    , submodel : String
    , partCount : Int
    , document : Document
    }


{-| The six starter hulls, in shipyard order: the four small hulls, then the
hulls of the computer's ships (`Sails.NpcShips`), the sloop and the frigate.
Each NPC hull's submodel has the same name and parts as in the NPC ship, so
the NPC ship itself is a build on that hull (`baseOf`).
-}
bases : List Base
bases =
    StarterBases.all
        |> List.filterMap (\s -> fromStarter s.file s.text)
        |> List.sortBy (\b -> Maybe.withDefault 99 (Dict.get b.id baseOrder))


baseOrder : Dict String Int
baseOrder =
    Dict.fromList [ ( "narrow-racer", 0 ), ( "wide-sturdy", 1 ), ( "long-cruiser", 2 ), ( "round-bow", 3 ), ( "sloop-hull", 4 ), ( "frigate-hull", 5 ) ]


finnishNames : Dict String String
finnishNames =
    Dict.fromList
        [ ( "narrow-racer", "Kapea salakuljettajan runko" )
        , ( "wide-sturdy", "Leveä vakaa runko" )
        , ( "long-cruiser", "Pitkä matkarunko" )
        , ( "round-bow", "Pyöreäkeulainen runko" )
        , ( "sloop-hull", "Slupin runko" )
        , ( "frigate-hull", "Fregatin runko" )
        ]


fromStarter : String -> String -> Maybe Base
fromStarter file text =
    let
        doc =
            Document.parse text

        id =
            String.replace ".mpd" "" file
    in
    case Document.mainPlacements doc of
        [ ref ] ->
            let
                nameEn =
                    String.lines text
                        |> List.filterMap
                            (\l ->
                                if String.startsWith "0 Name:" l then
                                    Just (String.trim (String.dropLeft 7 l))

                                else
                                    Nothing
                            )
                        |> List.head
                        |> Maybe.withDefault id
            in
            Just
                { id = id
                , nameEn = nameEn
                , nameFi = Maybe.withDefault nameEn (Dict.get id finnishNames)
                , submodel = ref.part
                , partCount = List.length (Document.placementsOf ref.part doc)
                , document = doc
                }

        _ ->
            Nothing


{-| The ship a new player starts with: the first starter hull (the narrow
racer) with a mast (antenna `3957a.dat`) and a sail (flag `2335.dat`) hung on
it, each placed where the editor would place it. It stands on a starter hull,
so it opens in the editor like any other build.
-}
firstShip : Maybe ( Base, Document )
firstShip =
    List.head bases |> Maybe.map (\base -> ( base, rig base.document ))


{-| Add a black mast to a hull, then a white sail on that mast.
-}
rig : Document -> Document
rig doc =
    let
        mainName =
            (Document.mainSubmodel doc).name

        ( withMast, mastId ) =
            Document.addPlacement mainName { part = mastPart, color = 0, matrix = dropMatrix DropPlacement.catalogLookup doc Set.empty mastPart } doc
    in
    Document.addPlacement mainName { part = sailPart, color = 15, matrix = dropMatrix DropPlacement.catalogLookup withMast (Set.singleton mastId) sailPart } withMast
        |> Tuple.first
        |> Document.clearTouched


mastPart : String
mastPart =
    "3957a.dat"


sailPart : String
sailPart =
    "2335.dat"


{-| The starter hull a build stands on: its main model holds exactly one
reference to a starter's hull submodel, and that submodel still holds all of
the starter's parts. A build made in the editor (and shared by link) has one;
other loaded models do not, and are not opened in the editor.
-}
baseOf : Document -> Maybe Base
baseOf doc =
    bases
        |> List.filter (\b -> baseIntact b doc)
        |> List.head


{-| Whether the build still holds the hull in one piece: one reference to the
hull submodel in the main model, and the submodel with all of its parts.
-}
baseIntact : Base -> Document -> Bool
baseIntact base doc =
    let
        refs =
            Document.mainPlacements doc
                |> List.filter (isBasePlacement base)
    in
    List.length refs == 1 && List.length (Document.placementsOf base.submodel doc) == base.partCount


{-| Whether a placement is the reference to the hull submodel.
-}
isBasePlacement : Base -> Placement -> Bool
isBasePlacement base placement =
    String.toLower (String.trim placement.part) == String.toLower base.submodel


{-| The 6x6 stud locked foundation baseplate starter for island plot building.
-}
plotBase : Base
plotBase =
    plotBaseFor ( 6, 6 )


{-| The locked foundation of a plot with this stud footprint: a 4 x 4 plate
(3031) for a 4 x 4 plot (the plot a fallen cottage leaves,
`Sails.Structures.ruinPlot`), else the 6 x 6 plate (3958) of `plotBase`.
Every size shares the foundation submodel's name, so `isFoundation` knows
them all.
-}
plotBaseFor : ( Int, Int ) -> Base
plotBaseFor footprint =
    let
        ( size, plate ) =
            if footprint == ( 4, 4 ) then
                ( "4x4", "3031.dat" )

            else
                ( "6x6", "3958.dat" )

        spaced =
            String.replace "x" " x " size

        ldrText =
            String.join "\n"
                [ "0 FILE main.ldr"
                , "0 Name: Plot " ++ size
                , "1 16 0 0 0 1 0 0 0 1 0 0 0 1 plot-foundation.ldr"
                , "0 NOFILE"
                , "0 FILE plot-foundation.ldr"
                , "0 Name: Plot Foundation " ++ size
                , "1 71 0 0 0 1 0 0 0 1 0 0 0 1 " ++ plate
                , "0 NOFILE"
                ]
    in
    { id = "plot-" ++ size
    , nameEn = "Plot " ++ spaced
    , nameFi = "Tontti " ++ spaced
    , submodel = "plot-foundation.ldr"
    , partCount = 1
    , document = Document.parse ldrText
    }


{-| Whether a main-model placement is the locked plot foundation submodel
(of any size, `plotBaseFor`).
-}
isFoundation : Placement -> Bool
isFoundation placement =
    isBasePlacement plotBase placement


{-| Count of player-placed bricks in a plot document (non-foundation main
placements, where each placed brick costs 1 gold coin).
-}
brickCount : Document -> Int
brickCount doc =
    Document.mainPlacements doc
        |> List.filter (not << isFoundation)
        |> List.length


{-| Check whether all non-foundation placements in `doc` fit within the plot's
stud footprint (centred at origin, e.g. 6x6 studs = ±60 LDU) and plate height
limit (`maxHeightPlates`, 1 plate = 8 LDU, LDraw -Y up).
-}
plotBoundsCheck : { footprintStuds : ( Int, Int ), maxHeightPlates : Int } -> Document -> { outOfFootprint : Bool, tooTall : Bool }
plotBoundsCheck bounds doc =
    let
        halfX =
            toFloat (Tuple.first bounds.footprintStuds) * 10.0 + 0.5

        halfZ =
            toFloat (Tuple.second bounds.footprintStuds) * 10.0 + 0.5

        minAllowedY =
            -(toFloat bounds.maxHeightPlates * 8.0) - 4.5

        boxes =
            Document.mainPlacements doc
                |> List.filter (not << isFoundation)
                |> List.concatMap (DropPlacement.worldParts doc)
                |> List.filterMap (DropPlacement.worldBox DropPlacement.catalogLookup)

        outsideFootprint box =
            Vec3.getX box.min
                < -halfX
                || Vec3.getX box.max
                > halfX
                || Vec3.getZ box.min
                < -halfZ
                || Vec3.getZ box.max
                > halfZ

        exceedsHeight box =
            Vec3.getY box.min < minAllowedY || Vec3.getY box.max > 0.5
    in
    { outOfFootprint = List.any outsideFootprint boxes
    , tooTall = List.any exceedsHeight boxes
    }



-- ── Where a new part goes ────────────────────────────────────────────────────


{-| The placement of a new `part` (`Game.DropPlacement`): on free studs of the
build, as close as possible to the selected parts (or to the middle of the
deck when nothing, or only the hull, is selected), with as many of its
anti-studs on studs as can be and without running into any part.

A part that holds a bar (a clip such as the flag or the sail, or a hollow-stud
bar hole such as the cone) added while a mast is selected hangs on the mast at
its top. Another part with no anti-studs goes on top of the selection, or of
the middle of the deck, lifted until it runs into nothing.
The part is never rotated: the player turns it after.

`lookup` reads the parts: `DropPlacement.cacheLookup` with the studio's part
cache in the builder (as `Studio.Core` snaps), `DropPlacement.catalogLookup`
where nothing is loaded (the starter ship).

-}
dropMatrix : DropPlacement.Lookup -> Document -> Set Int -> String -> Mat4
dropMatrix =
    DropPlacement.dropMatrix { hangClips = True, liftUntilClear = True, lot = Nothing, emptyTarget = Nothing }



-- ── What a part stands on ────────────────────────────────────────────────────


{-| Whether the part `piece` of a build (`build`, all of its leaf parts in world
space, e.g. `Document.flattenedPlacements`) stands on something: another part
reaches under its footprint (x and z, `overlapsAcross`) with its top at or
below the part's lowest point. That is the notion `Sails.ShipMesh.sailFootOf`
lowers the sails by, on the parts' connectivity boxes (the connection table,
`DropPlacement.catalogLookup`) instead of
their triangles, so it needs no loaded geometry. LDraw Y is down, and a box
includes its studs, so a top up to a stud's height (and a little slack) above
the lowest point still counts: the studs reach into the part standing on
them. A part's own box never counts (its top is far above its lowest point).

A sail with nothing under it floats: the game folds it down onto the deck
(`sailFootOf`), and the builder warns about it (`Pages.Build.shipChecks`).

-}
standsOnSomething : List WorldPart -> WorldPart -> Bool
standsOnSomething build piece =
    case DropPlacement.worldBox DropPlacement.catalogLookup piece of
        Just box ->
            let
                lowest =
                    Vec3.getY box.max

                under other =
                    (Vec3.getY other.min >= lowest - DropPlacement.studHeight - 0.5)
                        && DropPlacement.overlapsAcross box other
            in
            build
                |> List.filterMap (DropPlacement.worldBox DropPlacement.catalogLookup)
                |> List.any under

        Nothing ->
            True
