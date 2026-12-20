module BuildPageTest exposing (suite)

{-| The ship editor screen (`Pages.Build`) keeps the hull in one piece: with
the hull selected, the keys and buttons that would ungroup, delete, cut,
duplicate or regroup it leave the build as it was, while parts added from the
dock can still be turned, copied, pasted and deleted. Every starter hull
comes as one grouped piece, so it is locked with no hull lock of its own; the
grouping lock releases it into its bricks. The palette row keeps
its order while the same card is tapped again, and the full catalog opens
and closes from its button.
-}

import Expect
import Html.Attributes
import I18n
import LDraw.Document as Document exposing (Document)
import Pages.Build as Build exposing (BuilderTab(..), Msg(..))
import Sails.Analyze as Analyze exposing (Seaworthiness(..))
import Sails.Editor as Editor exposing (Base)
import Sails.I18n as T
import Sails.Ingest as Ingest
import Set
import Studio.Core as Core
import Studio.Shortcuts as Shortcuts exposing (TurnDirection(..))
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Viewport


suite : Test
suite =
    describe "Ship editor screen" (paletteTests :: List.map baseTest Editor.bases)


{-| The palette row and the full catalog, on the first starter hull.
-}
paletteTests : Test
paletteTests =
    case Editor.bases of
        base :: _ ->
            let
                opened =
                    open base

                firstCard =
                    List.head opened.recentParts
            in
            describe "palette and catalog"
                [ test "tapping the same card again keeps the palette order" <|
                    \_ ->
                        let
                            tapped =
                                opened |> step (AddPart "3039.dat") |> step (AddPart "3039.dat") |> step (AddPart "3039.dat")
                        in
                        Expect.all
                            [ \m -> Expect.equal opened.recentParts m.recentParts
                            , \m -> Expect.equal "3039.dat" m.activePart
                            , \m -> Expect.equal (partCount base.document + 3) (partCount (Build.document m))
                            ]
                            tapped
                , test "the tapped card moves to the front once the player moves on" <|
                    \_ ->
                        let
                            movedOn =
                                opened |> step (AddPart "3039.dat") |> step PaletteLeft
                        in
                        Expect.equal (Just "3039.dat") (List.head movedOn.recentParts)
                , test "the palette keeps its first card until then" <|
                    \_ ->
                        Expect.equal firstCard (List.head (step (AddPart "3039.dat") opened).recentParts)
                , test "the catalog button opens the catalog and closes it again" <|
                    \_ ->
                        Expect.equal [ True, False ]
                            [ (step ToggleCatalog opened).catalogOpen
                            , (opened |> step ToggleCatalog |> step ToggleCatalog).catalogOpen
                            ]
                , test "adding a part from the catalog closes it" <|
                    \_ ->
                        Expect.equal False (opened |> step ToggleCatalog |> step (AddPart "2335.dat")).catalogOpen
                , test "top toolbar drawer tabs toggle BasesTab, ShareTab and ReviewTab" <|
                    \_ ->
                        Expect.equal
                            [ BasesTab, BuildBricksTab, ShareTab, ReviewTab, BuildBricksTab ]
                            [ (step (SelectTab BasesTab) opened).activeTab
                            , (opened |> step (SelectTab BasesTab) |> step (SelectTab BasesTab)).activeTab
                            , (step (SelectTab ShareTab) opened).activeTab
                            , (opened |> step (SelectTab ShareTab) |> step (SelectTab ReviewTab)).activeTab
                            , (opened |> step (SelectTab ReviewTab) |> step (SelectTab ReviewTab)).activeTab
                            ]
                , test "evaluation AddPartList helper rigs a bare starter hull with mast and sail to seaworthy" <|
                    \_ ->
                        let
                            rigged =
                                opened
                                    |> step (SelectTab ReviewTab)
                                    |> step (AddPartList [ "3957a.dat", "2335.dat" ])

                            spec =
                                Ingest.ingestDocument "Rigged" (Build.document rigged)
                        in
                        Expect.all
                            [ \_ -> Expect.equal BuildBricksTab rigged.activeTab
                            , \_ -> Expect.equal 1 spec.mastPartCount
                            , \_ -> Expect.equal 1 spec.sailPartCount
                            , \_ -> Expect.equal Seaworthy (Analyze.analyzeShip spec).seaworthiness
                            ]
                            ()
                , test "top bar has a help button that toggles the builder help modal in ShipMode and PlotMode" <|
                    \_ ->
                        let
                            ( plotModel, _ ) =
                                Build.initPlot
                                    { ldrawBase = ""
                                    , ldrawFallbackBase = ""
                                    , supportsPointerEvents = True
                                    , language = I18n.En
                                    , width = 390
                                    , height = 844
                                    }
                                    { plotId = "test-plot"
                                    , budgetCoins = 20
                                    , existingBricks = 0
                                    , footprintStuds = ( 6, 6 )
                                    , maxHeightPlates = 24
                                    }
                                    Nothing

                            shipHelpView =
                                opened |> step ToggleHelp |> Build.view |> Query.fromHtml

                            plotHelpView =
                                plotModel |> step ToggleHelp |> Build.view |> Query.fromHtml
                        in
                        Expect.all
                            [ \_ ->
                                opened
                                    |> Build.view
                                    |> Query.fromHtml
                                    |> Query.find [ Html.Attributes.attribute "data-testid" "builder-topbar" |> Selector.attribute ]
                                    |> Query.find [ Html.Attributes.attribute "data-testid" "build-help" |> Selector.attribute ]
                                    |> Event.simulate Event.click
                                    |> Event.expect ToggleHelp
                            , \_ ->
                                shipHelpView
                                    |> Query.find [ Html.Attributes.attribute "data-testid" "build-help-mode" |> Selector.attribute ]
                                    |> Query.has [ Selector.text (T.buildShipModeHelp I18n.En) ]
                            , \_ ->
                                plotHelpView
                                    |> Query.find [ Html.Attributes.attribute "data-testid" "build-help-mode" |> Selector.attribute ]
                                    |> Query.has [ Selector.text (T.buildPlotModeHelp I18n.En) ]
                            , \_ ->
                                Expect.equal False (opened |> step ToggleHelp |> step CloseModal).helpOpen
                            ]
                            ()
                , test "toolbar exposes tip-forward, duplicate, paste, and tidy-up even on narrow phones" <|
                    \_ ->
                        let
                            narrow =
                                openSized 360 740 base

                            withBrick =
                                step (AddPart "3001.dat") narrow

                            plotFoundationSelected =
                                openPlot 360 740
                                    |> (\m ->
                                            let
                                                fid =
                                                    Document.mainPlacements (Build.document m)
                                                        |> List.map .id
                                                        |> List.head
                                                        |> Maybe.withDefault -1
                                            in
                                            step (StudioMsg (Core.SelectOnly fid)) m
                                       )

                            narrowHtml =
                                Query.fromHtml (Build.view withBrick)

                            attr k v =
                                Selector.attribute (Html.Attributes.attribute k v)
                        in
                        Expect.all
                            [ \_ ->
                                narrowHtml
                                    |> Query.find [ attr "data-testid" "tip-forward-button" ]
                                    |> Event.simulate Event.click
                                    |> Event.expect (Turn Shortcuts.TipForward)
                            , \_ ->
                                narrowHtml
                                    |> Query.find [ attr "data-testid" "modelling-toolbar" ]
                                    |> Query.has
                                        [ attr "aria-label" "Duplicate"
                                        , attr "aria-label" "Paste"
                                        , attr "data-testid" "tidy-up-button"
                                        ]
                            , \_ ->
                                Query.fromHtml (Build.view plotFoundationSelected)
                                    |> Query.find [ attr "data-testid" "tip-forward-button" ]
                                    |> Query.has [ Selector.disabled True ]
                            ]
                            ()
                , test "narrow mobile toolbar exposes copy and paste and CopySelected fills the clipboard" <|
                    \_ ->
                        let
                            narrow =
                                openSized 360 740 base

                            withBrick =
                                step (AddPart "3001.dat") narrow

                            copied =
                                step CopySelected withBrick

                            narrowHtml =
                                Query.fromHtml (Build.view withBrick)

                            attr k v =
                                Selector.attribute (Html.Attributes.attribute k v)
                        in
                        Expect.all
                            [ \_ ->
                                narrowHtml
                                    |> Query.find [ attr "data-testid" "modelling-toolbar" ]
                                    |> Query.has
                                        [ attr "data-testid" "copy-part-button"
                                        , attr "aria-label" "Paste"
                                        ]
                            , \_ ->
                                narrowHtml
                                    |> Query.find [ attr "data-testid" "copy-part-button" ]
                                    |> Event.simulate Event.click
                                    |> Event.expect CopySelected
                            , \_ -> Expect.equal False (Core.hasClipboard withBrick.studio)
                            , \_ -> Expect.equal True (Core.hasClipboard copied.studio)
                            ]
                            ()
                , test "dock stacks colours above parts on narrow portrait phones and stays inline on landscape/desktop" <|
                    \_ ->
                        let
                            layoutOf w h =
                                openSized w h base
                                    |> Build.view
                                    |> Query.fromHtml
                                    |> Query.find [ Selector.attribute (Html.Attributes.attribute "data-testid" "palette-row") ]

                            hasLayout expected =
                                Query.has [ Selector.attribute (Html.Attributes.attribute "data-layout" expected) ]
                        in
                        Expect.all
                            [ \_ -> layoutOf 390 844 |> hasLayout "stacked"
                            , \_ -> layoutOf 844 390 |> hasLayout "inline"
                            , \_ -> layoutOf 1024 768 |> hasLayout "inline"
                            ]
                            ()
                , test "camera globe toggle opens and closes the overlay" <|
                    \_ ->
                        let
                            closedView =
                                Query.fromHtml (Build.view opened)

                            toggled =
                                step ToggleCameraGlobe opened

                            openView =
                                Query.fromHtml (Build.view toggled)

                            attr k v =
                                Selector.attribute (Html.Attributes.attribute k v)
                        in
                        Expect.all
                            [ \_ ->
                                closedView
                                    |> Query.find [ attr "data-testid" "camera-globe-toggle" ]
                                    |> Event.simulate Event.click
                                    |> Event.expect ToggleCameraGlobe
                            , \_ ->
                                closedView
                                    |> Query.hasNot [ attr "data-testid" "camera-globe-overlay" ]
                            , \_ ->
                                openView
                                    |> Query.find [ attr "data-testid" "camera-globe-overlay" ]
                                    |> Query.find [ attr "data-testid" "camera-globe-close" ]
                                    |> Event.simulate Event.click
                                    |> Event.expect ToggleCameraGlobe
                            ]
                            ()
                , test "narrow move mode keeps undo, redo, step toggle and done visible and adjusts canvas height" <|
                    \_ ->
                        let
                            narrow =
                                openSized 360 740 base |> step (AddPart "3001.dat")

                            inMove =
                                step OpenMoveMode narrow

                            canvasHeightOf m =
                                m.studio.viewport.height

                            attr k v =
                                Selector.attribute (Html.Attributes.attribute k v)
                        in
                        Expect.all
                            [ \_ ->
                                Query.fromHtml (Build.view inMove)
                                    |> Query.find [ attr "data-testid" "movement-toolbar" ]
                                    |> Query.has
                                        [ attr "aria-label" "Undo"
                                        , attr "aria-label" "Redo"
                                        , attr "aria-label" "Move step"
                                        , attr "aria-label" "Done"
                                        ]
                            , \_ ->
                                Expect.lessThan (canvasHeightOf narrow) (canvasHeightOf inMove)
                            ]
                            ()
                , test "TidyUp preserves locked starter hull and plot foundation matrices" <|
                    \_ ->
                        let
                            withBrickOnShip =
                                step (AddPart "3001.dat") opened

                            tidiedShip =
                                step TidyUp withBrickOnShip

                            plotStart =
                                openPlot 1024 768

                            withBrickOnPlot =
                                step (AddPart "3001.dat") plotStart

                            foundationMatrices m =
                                Document.mainPlacements (Build.document m)
                                    |> List.filter Editor.isFoundation
                                    |> List.map (\p -> Debug.toString p.matrix)

                            tidiedPlot =
                                step TidyUp withBrickOnPlot
                        in
                        Expect.all
                            [ \_ -> Expect.equal True (Editor.baseIntact base (Build.document tidiedShip))
                            , \_ -> Expect.equal (foundationMatrices withBrickOnPlot) (foundationMatrices tidiedPlot)
                            ]
                            ()
                ]

        [] ->
            test "has starter hulls" (\_ -> Expect.fail "no starter hulls")


open : Base -> Build.Model
open base =
    openSized 390 844 base


openSized : Int -> Int -> Base -> Build.Model
openSized width height base =
    Build.init
        { ldrawBase = ""
        , ldrawFallbackBase = ""
        , supportsPointerEvents = True
        , language = I18n.En
        , width = width
        , height = height
        }
        base
        base.document
        |> Tuple.first


openPlot : Int -> Int -> Build.Model
openPlot width height =
    Build.initPlot
        { ldrawBase = ""
        , ldrawFallbackBase = ""
        , supportsPointerEvents = True
        , language = I18n.En
        , width = width
        , height = height
        }
        { plotId = "test-plot"
        , budgetCoins = 20
        , existingBricks = 0
        , footprintStuds = ( 6, 6 )
        , maxHeightPlates = 24
        }
        Nothing
        |> Tuple.first


baseTest : Base -> Test
baseTest base =
    let
        opened =
            open base

        baseId =
            Document.mainPlacements base.document |> List.map .id |> List.head |> Maybe.withDefault -1

        withBaseSelected =
            step (StudioMsg (Core.SelectOnly baseId)) opened

        attempts =
            [ ( "Ctrl+Shift+G ungroups", key "G" True True )
            , ( "Delete", key "Delete" False False )
            , ( "Backspace", key "Backspace" False False )
            , ( "Ctrl+X cuts", key "x" False True )
            , ( "Ctrl+D duplicates", key "d" False True )
            , ( "Ctrl+G regroups", key "g" False True )
            , ( "the delete button", DeleteSelected )
            ]
    in
    describe base.id
        (List.map
            (\( label, msg ) ->
                test (label ++ " leaves the hull in one piece") <|
                    \_ ->
                        let
                            after =
                                Build.document (step msg withBaseSelected)
                        in
                        Expect.all
                            [ \d -> Expect.equal True (Editor.baseIntact base d)
                            , \d -> Expect.equal (partCount base.document) (partCount d)
                            ]
                            after
            )
            attempts
            ++ [ test "the studio alone would ungroup it (so the checks above mean something)" <|
                    \_ ->
                        case key "G" True True of
                            StudioMsg studioMsg ->
                                let
                                    ( studio, _, _ ) =
                                        Core.update studioMsg withBaseSelected.studio
                                in
                                Expect.equal False (Editor.baseIntact base (Core.getDocument studio))

                            _ ->
                                Expect.fail "not a studio message"
               , test "added parts can be turned and deleted" <|
                    \_ ->
                        let
                            added =
                                opened |> step (AddPart "3001.dat") |> step (AddPart "3039.dat")

                            turned =
                                step (Turn Shortcuts.TurnLeft) added

                            deleted =
                                step DeleteSelected turned
                        in
                        Expect.all
                            [ \_ -> Expect.equal (partCount base.document + 2) (partCount (Build.document added))
                            , \_ -> Expect.notEqual (Build.document added |> placementMatrices) (Build.document turned |> placementMatrices)
                            , \_ -> Expect.equal (partCount base.document + 1) (partCount (Build.document deleted))
                            , \_ -> Expect.equal True (Editor.baseIntact base (Build.document deleted))
                            ]
                            ()
               , test "an added part can be copied and pasted" <|
                    \_ ->
                        let
                            pasted =
                                opened |> step (AddPart "3001.dat") |> step CopySelected |> step PasteSelected
                        in
                        Expect.all
                            [ \d -> Expect.equal (partCount base.document + 2) (partCount d)
                            , \d -> Expect.equal True (Editor.baseIntact base d)
                            ]
                            (Build.document pasted)
               , test "pasting a copy of the hull leaves the hull in one piece" <|
                    \_ ->
                        let
                            pasted =
                                withBaseSelected |> step (key "c" False True) |> step PasteSelected
                        in
                        Expect.all
                            [ \d -> Expect.equal (partCount base.document) (partCount d)
                            , \d -> Expect.equal True (Editor.baseIntact base d)
                            ]
                            (Build.document pasted)
               , test "picking a colour recolours the selected part" <|
                    \_ ->
                        let
                            added =
                                opened |> step (AddPart "3001.dat") |> step (PickColour 14)

                            colours =
                                Document.mainPlacements (Build.document added) |> List.map .color
                        in
                        Expect.equal True (List.member 14 colours)
               , test "the starter comes grouped, locked, with no hull lock button" <|
                    \_ ->
                        Expect.all
                            [ \_ -> Expect.equal [ base.submodel ] (List.map .part (Document.mainPlacements base.document))
                            , \_ -> Expect.equal True (Build.hullLocked opened)
                            , \_ ->
                                Build.view opened
                                    |> Query.fromHtml
                                    |> Query.hasNot [ Selector.attribute (Html.Attributes.attribute "data-testid" "base-lock") ]
                            ]
                            ()
               , test "a move-mode move leaves the grouped hull where it is" <|
                    \_ ->
                        let
                            added =
                                step (AddPart "3001.dat") opened

                            ids =
                                Document.mainPlacements (Build.document added) |> List.map .id |> Set.fromList

                            moved =
                                added
                                    |> step (StudioMsg (Core.Select ids))
                                    |> step OpenMoveMode
                                    |> step (MoveSelected Shortcuts.Left)

                            hullMatrix m =
                                Document.mainPlacements (Build.document m)
                                    |> List.filter (Editor.isBasePlacement base)
                                    |> List.map (\p -> Debug.toString p.matrix)
                        in
                        Expect.all
                            [ \_ -> Expect.equal (hullMatrix added) (hullMatrix moved)
                            , \_ -> Expect.notEqual (placementMatrices (Build.document added)) (placementMatrices (Build.document moved))
                            ]
                            ()
               , test "the grouping lock releases the hull into individual placements" <|
                    \_ ->
                        let
                            unlocked =
                                step (StudioMsg Core.ToggleGroupLock) withBaseSelected

                            doc =
                                Build.document unlocked
                        in
                        Expect.all
                            [ \_ -> Expect.equal False (Build.hullLocked unlocked)
                            , \_ -> Expect.equal False (List.any (Editor.isBasePlacement base) (Document.mainPlacements doc))
                            , \_ -> Expect.equal base.partCount (List.length (Document.mainPlacements doc))
                            ]
                            ()
               ]
        )


step : Msg -> Build.Model -> Build.Model
step msg model =
    let
        ( next, _, _ ) =
            Build.update msg model
    in
    next


key : String -> Bool -> Bool -> Msg
key k shift ctrl =
    StudioMsg
        (Core.ViewportMsg
            (Viewport.KeyPressed
                { key = k
                , shift = shift
                , ctrl = ctrl
                , meta = False
                , alt = False
                , repeat = False
                , targetTag = "BODY"
                , targetEditable = False
                , targetRole = ""
                }
            )
        )


partCount : Document -> Int
partCount doc =
    List.length (Document.flattenedPlacements doc)


placementMatrices : Document -> List String
placementMatrices doc =
    Document.mainPlacements doc |> List.map (\p -> Debug.toString p.matrix)
