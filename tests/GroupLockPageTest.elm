module GroupLockPageTest exposing (suite)

{-| The ship editor's palette row has one lock button, the grouping lock
(`Core.GroupLock`): greyed with nothing selected, LOCKED on one group and
OPEN on loose bricks. The starter hull comes as one grouped piece, so the
grouping lock is also the hull's lock (`Build.hullLocked`): there is no
separate hull lock, on a grouped hull or on a hull released into its bricks.
-}

import Expect
import Html.Attributes
import I18n
import LDraw.Document as Document
import Pages.Build as Build exposing (Msg(..))
import Sails.Editor as Editor exposing (Base)
import Set
import Studio.Core as Core
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


suite : Test
suite =
    case Editor.bases of
        base :: _ ->
            tests base

        [] ->
            test "there is a starter hull" <| \_ -> Expect.fail "no starter hulls"


tests : Base -> Test
tests base =
    let
        opened =
            open base

        nothingSelected =
            step (StudioMsg (Core.Select Set.empty)) opened

        hullId =
            Document.mainPlacements base.document |> List.map .id |> List.head |> Maybe.withDefault -1

        hullSelected =
            step (StudioMsg (Core.SelectOnly hullId)) opened

        twoBricks =
            let
                added =
                    opened |> step (AddPart "3001.dat") |> step (AddPart "3001.dat")

                ids =
                    Document.mainPlacements (Build.document added)
                        |> List.filter (\p -> p.part == "3001.dat")
                        |> List.map .id
            in
            step (StudioMsg (Core.Select (Set.fromList ids))) added
    in
    describe "Ship editor lock buttons"
        [ test "the grouping button is disabled with no selection" <|
            \_ ->
                groupLockButton nothingSelected
                    |> Query.has
                        [ Selector.attribute (Html.Attributes.attribute "data-state" "disabled")
                        , Selector.attribute (Html.Attributes.disabled True)
                        ]
        , test "the grouping button does nothing with no selection" <|
            \_ ->
                groupLockButton nothingSelected
                    |> Event.simulate Event.click
                    |> Event.toResult
                    |> Expect.err
        , test "the grouping button shows LOCKED on a group" <|
            \_ ->
                Expect.all
                    [ \m -> Expect.equal Core.GroupLockLocked (Core.groupLock m.studio)
                    , \m ->
                        groupLockButton m
                            |> Query.has
                                [ Selector.attribute (Html.Attributes.attribute "data-state" "locked")
                                , Selector.attribute (Html.Attributes.disabled False)
                                ]
                    ]
                    hullSelected
        , test "the grouping button shows OPEN on loose bricks and pressing it locks them into one group" <|
            \_ ->
                Expect.all
                    [ \m -> groupLockButton m |> Query.has [ Selector.attribute (Html.Attributes.attribute "data-state" "open") ]
                    , \m ->
                        groupLockButton m
                            |> Event.simulate Event.click
                            |> Event.expect (StudioMsg Core.ToggleGroupLock)
                    , \m -> Expect.equal Core.GroupLockLocked (Core.groupLock (step (StudioMsg Core.ToggleGroupLock) m).studio)
                    ]
                    twoBricks
        , test "a starter hull comes as one grouped piece and is locked" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal 1 (List.length (Document.mainPlacements base.document))
                    , \_ -> Expect.equal True (Build.hullLocked opened)
                    ]
                    ()
        , test "there is no hull lock button on a grouped starter hull" <|
            \_ ->
                Build.view opened
                    |> Query.fromHtml
                    |> Query.hasNot [ Selector.attribute (Html.Attributes.attribute "data-testid" "base-lock") ]
        , test "the grouping lock on the selected hull releases it into its bricks" <|
            \_ ->
                let
                    released =
                        step (StudioMsg Core.ToggleGroupLock) hullSelected

                    doc =
                        Build.document released
                in
                Expect.all
                    [ \_ -> Expect.equal False (Build.hullLocked released)
                    , \_ -> Expect.equal False (List.any (Editor.isBasePlacement base) (Document.mainPlacements doc))
                    , \_ -> Expect.equal base.partCount (List.length (Document.mainPlacements doc))
                    ]
                    ()
        , test "a loose hull shows no hull lock and its bricks can be deleted" <|
            \_ ->
                let
                    released =
                        step (StudioMsg Core.ToggleGroupLock) hullSelected

                    brickId =
                        Document.mainPlacements (Build.document released) |> List.map .id |> List.head |> Maybe.withDefault -1

                    deleted =
                        released |> step (StudioMsg (Core.SelectOnly brickId)) |> step DeleteSelected
                in
                Expect.all
                    [ \_ ->
                        Build.view released
                            |> Query.fromHtml
                            |> Query.hasNot [ Selector.attribute (Html.Attributes.attribute "data-testid" "base-lock") ]
                    , \_ -> Expect.equal (base.partCount - 1) (List.length (Document.mainPlacements (Build.document deleted)))
                    ]
                    ()
        , test "undoing the release groups and locks the hull again" <|
            \_ ->
                let
                    undone =
                        hullSelected |> step (StudioMsg Core.ToggleGroupLock) |> step Undo
                in
                Expect.all
                    [ \m -> Expect.equal True (Build.hullLocked m)
                    , \m -> Expect.equal True (Editor.baseIntact base (Build.document m))
                    ]
                    undone
        ]


groupLockButton : Build.Model -> Query.Single Msg
groupLockButton model =
    Build.view model
        |> Query.fromHtml
        |> Query.find [ Selector.attribute (Html.Attributes.attribute "data-testid" "group-lock") ]


open : Base -> Build.Model
open base =
    Build.init
        { ldrawBase = ""
        , ldrawFallbackBase = ""
        , supportsPointerEvents = True
        , language = I18n.En
        , width = 390
        , height = 844
        }
        base
        base.document
        |> Tuple.first


step : Msg -> Build.Model -> Build.Model
step msg model =
    let
        ( next, _, _ ) =
            Build.update msg model
    in
    next
