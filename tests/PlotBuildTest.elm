module PlotBuildTest exposing (suite)

{-| Unit tests for island plot building mode (`Pages.Build.PlotMode` and
`Sails.Editor` plot helpers):

  - `initPlot` starts with 0 net cost on an empty 6x6 locked foundation, or
    tracks edits relative to `existingBricks` when editing an existing building,
  - `1 gold coin = 1 brick`: adding bricks increments `netCost` by 1 and blocks
    placements (including paste / duplicate) beyond `budgetCoins`,
  - deleting bricks from an existing building produces a negative `netCost`
    (refund) while keeping the foundation locked,
  - `Editor.plotPartCategories` excludes ship-only parts (masts, sails, cannons,
    ship's wheel),
  - footprint (`±60` LDU for 6x6 studs) and `maxHeightPlates` bounds are
    checked and gate `Finish`,
  - the top bar shows the Coins badge and hides ship checks and the hull
    switcher.

-}

import Dict
import Expect
import Html.Attributes
import I18n
import LDraw.Connectivity as Connectivity
import LDraw.Document as Document exposing (Document)
import LDraw.Resolve exposing (PartStatus(..))
import Math.Matrix4 as Mat4
import Math.Vector3 as Vec3 exposing (vec3)
import Pages.Build as Build exposing (Msg(..), Outcome(..), PlotCheck(..), PlotConfig)
import Render.Camera as Camera
import Sails.Editor as Editor
import Sails.IslandDressing as IslandDressing
import Sails.Render as Render
import Sails.Scenery as Scenery
import Set
import Studio.Core as Core
import Studio.Shortcuts as StudioShortcuts
import TabledParts
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


suite : Test
suite =
    describe "Plot building mode"
        [ foundationAndCatalogTests
        , budgetAndRefundTests
        , boundsAndViewTests
        , inWorldBackdropTests
        ]


defaultPlot : Int -> Int -> PlotConfig
defaultPlot budget existing =
    { plotId = "island-1-plot-a"
    , budgetCoins = budget
    , existingBricks = existing
    , footprintStuds = ( 6, 6 )
    , maxHeightPlates = 24
    }


openPlot : PlotConfig -> Maybe Document -> Build.Model
openPlot plotConfig maybeDoc =
    Build.initPlot
        { ldrawBase = ""
        , ldrawFallbackBase = ""
        , supportsPointerEvents = True
        , language = I18n.En
        , width = 800
        , height = 600
        }
        plotConfig
        maybeDoc
        |> Tuple.first


step : Msg -> Build.Model -> Build.Model
step msg model =
    Build.update msg model |> (\( m, _, _ ) -> m)


stepOutcome : Msg -> Build.Model -> ( Build.Model, Outcome )
stepOutcome msg model =
    Build.update msg model |> (\( m, _, out ) -> ( m, out ))


foundationAndCatalogTests : Test
foundationAndCatalogTests =
    describe "foundation and architectural catalog"
        [ test "initPlot starts with 0 net cost and 0 bricks on empty plot" <|
            \_ ->
                let
                    model =
                        openPlot (defaultPlot 5 0) Nothing
                in
                Expect.all
                    [ \m -> Expect.equal 0 (Build.netCost m)
                    , \m -> Expect.equal 0 (Editor.brickCount (Build.document m))
                    , \m -> Expect.equal True (Build.hullLocked m)
                    , \m -> Expect.equal True (Editor.baseIntact Editor.plotBase (Build.document m))
                    ]
                    model
        , test "plotBase starts with Light Bluish Gray (71) 3958.dat" <|
            \_ ->
                let
                    parts =
                        Document.placementsOf Editor.plotBase.submodel Editor.plotBase.document
                            |> List.map (\p -> ( p.part, p.color ))
                in
                Expect.equal [ ( "3958.dat", 71 ) ] parts
        , test "a 4 x 4 plot (a fallen cottage's) opens on a locked 4 x 4 plate (3031) foundation" <|
            \_ ->
                let
                    plot =
                        defaultPlot 5 0

                    model =
                        openPlot { plot | footprintStuds = ( 4, 4 ) } Nothing

                    base =
                        Editor.plotBaseFor ( 4, 4 )
                in
                Expect.all
                    [ \m -> Expect.equal True (Editor.baseIntact base (Build.document m))
                    , \m -> Expect.equal 0 (Editor.brickCount (Build.document m))
                    , \_ -> Expect.equal [ ( "3031.dat", 71 ) ] (Document.placementsOf base.submodel base.document |> List.map (\p -> ( p.part, p.color )))
                    , \_ -> Expect.equal True (List.all Editor.isFoundation (Document.mainPlacements base.document))
                    ]
                    model
        , test "foundation cannot be deleted, cut, ungrouped, or moved" <|
            \_ ->
                let
                    model =
                        openPlot (defaultPlot 5 0) Nothing

                    foundationIds =
                        Document.mainPlacements (Build.document model)
                            |> List.filter Editor.isFoundation
                            |> List.map .id

                    beforeMatrices =
                        Document.mainPlacements (Build.document model)
                            |> List.filter Editor.isFoundation
                            |> List.map .matrix

                    selected =
                        model |> step (SelectPlacements foundationIds)

                    afterDelete =
                        selected |> step DeleteSelected

                    afterCut =
                        selected |> step (StudioMsg Core.CutSelection)

                    afterUngroup =
                        selected |> step (StudioMsg Core.ToggleGroupLock)

                    afterRaise =
                        selected |> step Raise

                    afterTurn =
                        selected |> step (Turn StudioShortcuts.TurnLeft)

                    matricesOf m =
                        Document.mainPlacements (Build.document m)
                            |> List.filter Editor.isFoundation
                            |> List.map .matrix
                in
                Expect.all
                    [ \m -> Expect.equal True (Editor.baseIntact Editor.plotBase (Build.document m))
                    , \m -> Expect.equal True (Editor.baseIntact Editor.plotBase (Build.document afterCut))
                    , \m -> Expect.equal True (Editor.baseIntact Editor.plotBase (Build.document afterUngroup))
                    , \_ -> Expect.equal beforeMatrices (matricesOf afterRaise)
                    , \_ -> Expect.equal beforeMatrices (matricesOf afterTurn)
                    ]
                    afterDelete
        , test "foundation can be recoloured in PlotMode with 0 coin cost" <|
            \_ ->
                let
                    model =
                        openPlot (defaultPlot 5 0) Nothing

                    foundationIds =
                        Document.mainPlacements (Build.document model)
                            |> List.filter Editor.isFoundation
                            |> List.map .id

                    afterRecolor =
                        model
                            |> step (SelectPlacements foundationIds)
                            |> step (PickColour 4)

                    foundationParts =
                        Document.placementsOf Editor.plotBase.submodel (Build.document afterRecolor)
                            |> List.map (\p -> ( p.part, p.color ))
                in
                Expect.all
                    [ \_ -> Expect.equal [ ( "3958.dat", 4 ) ] foundationParts
                    , \_ -> Expect.equal True (Editor.baseIntact Editor.plotBase (Build.document afterRecolor))
                    , \_ -> Expect.equal 0 (Build.netCost afterRecolor)
                    , \_ -> Expect.equal 0 (Editor.brickCount (Build.document afterRecolor))
                    ]
                    ()
        , test "plotPartCategories excludes ship-only parts and keeps curated architectural parts" <|
            \_ ->
                let
                    allParts =
                        Editor.plotPartCategories
                            |> List.concatMap .parts

                    files =
                        allParts
                            |> List.map .file
                            |> Set.fromList

                    unknownParts =
                        allParts
                            |> List.filter (\p -> Connectivity.knownCatalogPart p.file == Nothing)
                            |> List.map .file
                in
                Expect.all
                    [ \_ -> Expect.equal [ "Walls & Masonry", "Doors, Windows & Arches", "Roofs & Slopes", "Plates, Tiles & Details" ] (List.map .titleEn Editor.plotPartCategories)
                    , \_ -> Expect.equal [] unknownParts
                    , \_ -> Expect.equal [] (TabledParts.notVisible (List.map .file allParts))
                    , \_ -> Expect.equal [] (TabledParts.staleHiddenPaletteParts (List.map .file allParts))
                    , \_ -> Expect.equal False (Set.member "3957a.dat" files)
                    , \_ -> Expect.equal False (Set.member "43888.dat" files)
                    , \_ -> Expect.equal False (Set.member "2335.dat" files)
                    , \_ -> Expect.equal False (Set.member "32828.dat" files)
                    , \_ -> Expect.equal False (Set.member "3829c01.dat" files)
                    , \_ -> Expect.equal True (Set.member "3001.dat" files)
                    , \_ -> Expect.equal True (Set.member "60592.dat" files)
                    , \_ -> Expect.equal True (Set.member "3037.dat" files)
                    , \_ -> Expect.equal True (Set.member "3020.dat" files)
                    , \_ -> Expect.equal True (Set.member "3068b.dat" files)
                    , \_ -> Expect.equal True (Set.member "32607.dat" files)
                    ]
                    ()
        ]


budgetAndRefundTests : Test
budgetAndRefundTests =
    describe "budget and refund (1 coin = 1 brick)"
        [ test "adding bricks increments netCost by 1 per brick and blocks beyond budgetCoins" <|
            \_ ->
                let
                    model =
                        openPlot (defaultPlot 2 0) Nothing

                    afterTwo =
                        model
                            |> step (AddPart "3001.dat")
                            |> step (AddPartInColour 4 "3004.dat")

                    afterThird =
                        afterTwo |> step (AddPart "3005.dat")
                in
                Expect.all
                    [ \_ -> Expect.equal 2 (Build.netCost afterTwo)
                    , \_ -> Expect.equal 2 (Editor.brickCount (Build.document afterTwo))
                    , \_ -> Expect.equal 2 (Build.netCost afterThird)
                    , \_ -> Expect.equal 2 (Editor.brickCount (Build.document afterThird))
                    , \_ -> Expect.notEqual Nothing afterThird.notice
                    ]
                    ()
        , test "AddPartList stops at budgetCoins" <|
            \_ ->
                let
                    model =
                        openPlot (defaultPlot 2 0) Nothing
                            |> step (AddPartList [ "3001.dat", "3004.dat", "3005.dat" ])
                in
                Expect.equal 2 (Build.netCost model)
        , test "PasteSelected and StudioMsg duplicateSelection cannot exceed budgetCoins" <|
            \_ ->
                let
                    withTwo =
                        openPlot (defaultPlot 2 0) Nothing
                            |> step (AddPart "3001.dat")
                            |> step (AddPart "3004.dat")

                    brickIds =
                        Document.mainPlacements (Build.document withTwo)
                            |> List.filter (not << Editor.isFoundation)
                            |> List.map .id

                    afterPaste =
                        withTwo
                            |> step (SelectPlacements (List.take 1 brickIds))
                            |> step CopySelected
                            |> step PasteSelected

                    afterDup =
                        withTwo
                            |> step (SelectPlacements (List.take 1 brickIds))
                            |> step (StudioMsg (Core.update Core.DuplicateSelection |> (\_ -> Core.DuplicateSelection)))
                in
                Expect.all
                    [ \_ -> Expect.equal 2 (Build.netCost afterPaste)
                    , \_ -> Expect.equal 2 (Build.netCost afterDup)
                    ]
                    ()
        , test "editing an existing building starts at 0 netCost and deleting bricks produces negative netCost (refund)" <|
            \_ ->
                let
                    existingDoc =
                        openPlot (defaultPlot 10 0) Nothing
                            |> step (AddPart "3001.dat")
                            |> step (AddPart "3004.dat")
                            |> step (AddPart "3005.dat")
                            |> Build.document

                    editing =
                        openPlot (defaultPlot 2 3) (Just existingDoc)

                    brickIds =
                        Document.mainPlacements (Build.document editing)
                            |> List.filter (not << Editor.isFoundation)
                            |> List.map .id

                    afterDeleteTwo =
                        editing
                            |> step (SelectPlacements (List.take 2 brickIds))
                            |> step DeleteSelected
                in
                Expect.all
                    [ \_ -> Expect.equal 3 (Editor.brickCount existingDoc)
                    , \_ -> Expect.equal 0 (Build.netCost editing)
                    , \_ -> Expect.equal -2 (Build.netCost afterDeleteTwo)
                    , \_ -> Expect.equal 1 (Editor.brickCount (Build.document afterDeleteTwo))
                    ]
                    ()
        ]


boundsAndViewTests : Test
boundsAndViewTests =
    describe "footprint bounds and top bar view"
        [ test "valid build inside 6x6 footprint and height passes checks and allows Finish" <|
            \_ ->
                let
                    plot =
                        defaultPlot 5 0

                    model =
                        openPlot plot Nothing
                            |> step (AddPart "3001.dat")

                    ( _, outcome ) =
                        stepOutcome Finish model
                in
                Expect.all
                    [ \_ -> Expect.equal [] (Build.plotChecks plot (Build.document model))
                    , \_ ->
                        case outcome of
                            Finished _ ->
                                Expect.pass

                            _ ->
                                Expect.fail "Expected Finish to succeed"
                    ]
                    ()
        , test "6x6x24 building at full footprint (-60..60) and height (24 plates = 192 LDU) passes, while >6x6 or >24 plates fails" <|
            \_ ->
                let
                    plot =
                        defaultPlot 20 0

                    mainName =
                        (Document.mainSubmodel Editor.plotBase.document).name

                    addAt ( part, ( x, y, z ) ) doc =
                        Document.addPlacement mainName
                            { part = part, color = 4, matrix = Mat4.makeTranslate3 x y z }
                            doc
                            |> Tuple.first

                    -- Corners at x = ±50, z = ±50 span -60..60 LDU; 8 stacked 1x1 bricks
                    -- (y = -24 .. -192) reach 24 plates = 192 LDU high.
                    validMaxDoc =
                        List.foldl addAt
                            Editor.plotBase.document
                            ([ ( "3005.dat", ( -50, -24, -50 ) )
                             , ( "3005.dat", ( 50, -24, -50 ) )
                             , ( "3005.dat", ( -50, -24, 50 ) )
                             , ( "3005.dat", ( 50, -24, 50 ) )
                             ]
                                ++ List.map (\i -> ( "3005.dat", ( 0, toFloat (-24 * i), 0 ) )) (List.range 1 8)
                            )

                    validModel =
                        openPlot plot (Just validMaxDoc)

                    ( _, validOutcome ) =
                        stepOutcome Finish validModel

                    tooWideDoc =
                        addAt ( "3005.dat", ( 70, -24, 0 ) ) validMaxDoc

                    tooWideModel =
                        openPlot plot (Just tooWideDoc)

                    ( _, tooWideOutcome ) =
                        stepOutcome Finish tooWideModel

                    tooTallDoc =
                        addAt ( "3024.dat", ( 0, -200, 0 ) ) validMaxDoc

                    tooTallModel =
                        openPlot plot (Just tooTallDoc)

                    ( _, tooTallOutcome ) =
                        stepOutcome Finish tooTallModel
                in
                Expect.all
                    [ \_ ->
                        Expect.equal { outOfFootprint = False, tooTall = False }
                            (Editor.plotBoundsCheck { footprintStuds = ( 6, 6 ), maxHeightPlates = 24 } validMaxDoc)
                    , \_ -> Expect.equal [] (Build.plotChecks plot validMaxDoc)
                    , \_ ->
                        case validOutcome of
                            Finished _ ->
                                Expect.pass

                            _ ->
                                Expect.fail "Expected 6x6x24 build to pass Finish"
                    , \_ ->
                        Expect.equal { outOfFootprint = True, tooTall = False }
                            (Editor.plotBoundsCheck { footprintStuds = ( 6, 6 ), maxHeightPlates = 24 } tooWideDoc)
                    , \_ -> Expect.equal [ OutOfFootprint ] (Build.plotChecks plot tooWideDoc)
                    , \_ -> Expect.equal Stay tooWideOutcome
                    , \_ ->
                        Expect.equal { outOfFootprint = False, tooTall = True }
                            (Editor.plotBoundsCheck { footprintStuds = ( 6, 6 ), maxHeightPlates = 24 } tooTallDoc)
                    , \_ -> Expect.equal [ TooTall ] (Build.plotChecks plot tooTallDoc)
                    , \_ -> Expect.equal Stay tooTallOutcome
                    ]
                    ()
        , test "placement outside 6x6 footprint triggers OutOfFootprint and gates Finish" <|
            \_ ->
                let
                    plot =
                        defaultPlot 5 0

                    mainName =
                        (Document.mainSubmodel Editor.plotBase.document).name

                    ( outDoc, _ ) =
                        Document.addPlacement mainName
                            { part = "3005.dat", color = 4, matrix = Mat4.makeTranslate3 70 -24 0 }
                            Editor.plotBase.document

                    model =
                        openPlot plot (Just outDoc)

                    ( afterFinish, outcome ) =
                        stepOutcome Finish model
                in
                Expect.all
                    [ \_ -> Expect.equal [ OutOfFootprint ] (Build.plotChecks plot outDoc)
                    , \_ -> Expect.equal Stay outcome
                    , \_ -> Expect.notEqual Nothing afterFinish.notice
                    ]
                    ()
        , test "placement above maxHeightPlates triggers TooTall and gates Finish" <|
            \_ ->
                let
                    plot =
                        { plotId = "short-plot"
                        , budgetCoins = 5
                        , existingBricks = 0
                        , footprintStuds = ( 6, 6 )
                        , maxHeightPlates = 3
                        }

                    mainName =
                        (Document.mainSubmodel Editor.plotBase.document).name

                    -- 1 brick = 24 LDU = 3 plates; placing at Y = -48 puts top at -52 LDU (> 3 plates)
                    ( tallDoc, _ ) =
                        Document.addPlacement mainName
                            { part = "3005.dat", color = 4, matrix = Mat4.makeTranslate3 0 -48 0 }
                            Editor.plotBase.document

                    model =
                        openPlot plot (Just tallDoc)

                    ( _, outcome ) =
                        stepOutcome Finish model
                in
                Expect.all
                    [ \_ -> Expect.equal [ TooTall ] (Build.plotChecks plot tallDoc)
                    , \_ -> Expect.equal Stay outcome
                    ]
                    ()
        , test "top bar shows Coins badge and hides ship checks and hull switcher" <|
            \_ ->
                let
                    model =
                        openPlot (defaultPlot 5 0) Nothing
                            |> step (AddPart "3001.dat")

                    query =
                        Build.view model |> Query.fromHtml
                in
                Expect.all
                    [ \q ->
                        q
                            |> Query.find [ Selector.attribute (Html.Attributes.attribute "data-testid" "plot-coins-badge") ]
                            |> Query.has [ Selector.text "Coins: 1 / 5 (1 brick = 1 coin)" ]
                    , \q ->
                        q
                            |> Query.findAll [ Selector.attribute (Html.Attributes.attribute "data-hulls-toggle" "") ]
                            |> Query.count (Expect.equal 0)
                    , \q ->
                        q
                            |> Query.findAll [ Selector.attribute (Html.Attributes.attribute "data-testid" "builder-checks") ]
                            |> Query.count (Expect.equal 0)
                    ]
                    query
        ]


inWorldBackdropTests : Test
inWorldBackdropTests =
    describe "in-world archipelago backdrop alignment"
        [ test "plotCameraToWorld maps foundation bottom (0,-8,0) to plot.spot and scales clip planes by metersPerLdu" <|
            \_ ->
                let
                    plot : IslandDressing.PlotPlan
                    plot =
                        { id = "isl-0-plot-0"
                        , island = 0
                        , spot = { x = 42.5, y = 3.2, z = -18.0, bearing = 90.0 }
                        , widthStuds = 6
                        , depthStuds = 6
                        }

                    baseCam =
                        Camera.init
                            |> Camera.setSceneRadius 20000.0

                    -- Target right at the foundation plate bottom (0, -8, 0) in LDU render space.
                    cam =
                        { baseCam | target = vec3 0 -8 0, distance = 250.0 }

                    world =
                        Render.plotCameraToWorld plot cam

                    expectedDist =
                        Vec3.distance (Camera.position cam) (Camera.lookTarget cam) * Scenery.metersPerLdu
                in
                Expect.all
                    [ \_ -> Expect.within (Expect.Absolute 1.0e-4) 0 (Vec3.distance (vec3 42.5 3.2 -18.0) world.target)
                    , \_ -> Expect.within (Expect.Absolute 1.0e-4) expectedDist (Vec3.distance world.eye world.target)
                    , \_ -> Expect.within (Expect.Absolute 1.0e-6) (Camera.nearPlane cam * Scenery.metersPerLdu) world.near
                    , \_ -> Expect.within (Expect.Absolute 1.0e-4) (Camera.farPlane cam * Scenery.metersPerLdu) world.far
                    ]
                    ()
        , test "initPlotWithPartCache seeds host part cache and setMinSceneRadius holds far plane floor" <|
            \_ ->
                let
                    hostCache =
                        Dict.fromList [ ( "3958.dat", Loaded [] ), ( "custom-house-part.dat", Loaded [] ) ]

                    ( model, _ ) =
                        Build.initPlotWithPartCache hostCache
                            { ldrawBase = ""
                            , ldrawFallbackBase = ""
                            , supportsPointerEvents = True
                            , language = I18n.En
                            , width = 800
                            , height = 600
                            }
                            (defaultPlot 10 0)
                            Nothing

                    configured =
                        Build.setMinSceneRadius 20000.0 model
                in
                Expect.all
                    [ \m -> Expect.equal (Just (Loaded [])) (Dict.get "custom-house-part.dat" m.studio.viewport.partCache)
                    , \m -> Expect.atLeast 20000.0 m.studio.viewport.camera.sceneRadius
                    ]
                    configured
        ]
