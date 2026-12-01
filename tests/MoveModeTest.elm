module MoveModeTest exposing (suite)

{-| The ship editor's movement mode: `OpenMoveMode` keeps the selection it
opened on, a change of selection or `CloseMoveMode` closes it, and
`MoveSelected` moves the selected bricks one `StepSize` step (Brick Play's
Stud, half stud and Bit) as one undoable edit, leaving the locked hull where
it is. Two quick taps on a selected brick (`TapTimed`) open it too.
-}

import Expect
import Game.MoveMode exposing (StepSize(..))
import I18n
import LDraw.Document as Document
import Math.Matrix4 as Mat4
import Pages.Build as Build exposing (Msg(..))
import Sails.Editor as Editor exposing (Base)
import Set
import Studio.Core as Core
import Studio.Shortcuts as StudioShortcuts
import Test exposing (Test, describe, test)
import Time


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

        hullIds =
            Document.mainPlacements base.document |> List.map .id

        hullSelected =
            step (StudioMsg (Core.Select (Set.fromList hullIds))) opened

        added =
            opened |> step (AddPart "3001.dat") |> step (AddPart "3001.dat")

        brickIds =
            Document.mainPlacements (Build.document added)
                |> List.filter (\p -> p.part == "3001.dat")
                |> List.map .id

        oneBrick =
            case brickIds of
                id :: _ ->
                    step (StudioMsg (Core.Select (Set.singleton id))) added

                [] ->
                    added

        twoBricks =
            step (StudioMsg (Core.Select (Set.fromList brickIds))) added

        moveUpBy size model =
            let
                before =
                    positions model

                after =
                    model |> step OpenMoveMode |> step (SetStepSize size) |> step (MoveSelected StudioShortcuts.Up) |> positions
            in
            List.map2 (\( _, y0 ) ( _, y1 ) -> y0 - y1) before after
    in
    describe "Ship editor movement mode"
        [ test "the mode opens on a selected brick and closes again" <|
            \_ ->
                let
                    inMode =
                        step OpenMoveMode oneBrick
                in
                Expect.equal
                    [ Just oneBrick.studio.selection, Nothing ]
                    [ inMode.moveMode, (step CloseMoveMode inMode).moveMode ]
        , test "the mode does not open with nothing selected" <|
            \_ ->
                (opened |> step (StudioMsg (Core.Select Set.empty)) |> step OpenMoveMode).moveMode
                    |> Expect.equal Nothing
        , test "a change of selection closes the mode" <|
            \_ ->
                (oneBrick |> step OpenMoveMode |> step (StudioMsg (Core.Select (Set.fromList brickIds)))).moveMode
                    |> Expect.equal Nothing
        , test "opening another drawer closes the mode" <|
            \_ ->
                (oneBrick |> step OpenMoveMode |> step (SelectTab Build.ReviewTab)).moveMode
                    |> Expect.equal Nothing
        , test "closing resets the step and leaves fine mode" <|
            \_ ->
                let
                    closed =
                        oneBrick |> step OpenMoveMode |> step (SetStepSize Bit) |> step CloseMoveMode
                in
                Expect.equal ( Stud, False ) ( closed.stepSize, Core.fineMove closed.studio )
        , test "moves keep the mode open" <|
            \_ ->
                (oneBrick |> step OpenMoveMode |> step (MoveSelected StudioShortcuts.Up) |> step (MoveSelected StudioShortcuts.Right)).moveMode
                    |> Expect.equal (Just oneBrick.studio.selection)
        , test "MoveSelected Up changes the build and one Undo restores it" <|
            \_ ->
                let
                    moved =
                        oneBrick |> step OpenMoveMode |> step (MoveSelected StudioShortcuts.Up)
                in
                Expect.all
                    [ \m -> Expect.notEqual (Build.document oneBrick) (Build.document m)
                    , \m -> Expect.equal (Build.document oneBrick) (Build.document (step Undo m))
                    ]
                    moved
        , test "two selected bricks both move by the same amount" <|
            \_ ->
                let
                    moved =
                        twoBricks |> step OpenMoveMode |> step (MoveSelected StudioShortcuts.Right)

                    deltas =
                        List.map2 (\( x0, _ ) ( x1, _ ) -> delta x0 x1) (positions twoBricks) (positions moved)
                in
                case deltas of
                    [ a, b ] ->
                        Expect.all
                            [ \_ -> Expect.equal a b
                            , \_ -> Expect.equal 20 (round (abs a.x + abs a.z))
                            ]
                            ()

                    _ ->
                        Expect.fail ("expected two bricks, got " ++ String.fromInt (List.length deltas))
        , test "the locked hull does not open the mode or move" <|
            \_ ->
                let
                    moved =
                        hullSelected |> step OpenMoveMode |> step (MoveSelected StudioShortcuts.Up) |> step (MoveSelected StudioShortcuts.Left)
                in
                Expect.all
                    [ \m -> Expect.equal Nothing m.moveMode
                    , \m -> Expect.equal (Build.document hullSelected) (Build.document m)
                    ]
                    moved
        , test "with the locked hull and a brick selected only the brick moves" <|
            \_ ->
                let
                    both =
                        step (StudioMsg (Core.Select (Set.fromList (hullIds ++ List.take 1 brickIds)))) added

                    moved =
                        both |> step OpenMoveMode |> step (MoveSelected StudioShortcuts.Up)

                    hullOf m =
                        Document.mainPlacements (Build.document m) |> List.filter (\p -> List.member p.id hullIds)
                in
                Expect.all
                    [ \m -> Expect.equal (Just both.studio.selection) m.moveMode
                    , \m -> Expect.equal (hullOf both) (hullOf m)
                    , \m -> Expect.notEqual (positions both) (positions m)
                    ]
                    moved
        , test "with the mode closed the step size and moves do nothing" <|
            \_ ->
                let
                    closed =
                        oneBrick |> step (SetStepSize Bit) |> step (MoveSelected StudioShortcuts.Up)
                in
                Expect.equal
                    ( Stud, False, Build.document oneBrick )
                    ( closed.stepSize, Core.fineMove closed.studio, Build.document closed )
        , test "the step size sets how far a move goes" <|
            \_ ->
                Expect.equal
                    [ [ 24, 24 ], [ 8, 8 ], [ 1, 1 ] ]
                    [ moveUpBy Stud twoBricks, moveUpBy HalfStud twoBricks, moveUpBy Bit twoBricks ]
        , test "the builder's own Raise keeps its plate step after a move" <|
            \_ ->
                let
                    afterMove =
                        twoBricks |> step OpenMoveMode |> step (MoveSelected StudioShortcuts.Up)

                    raised =
                        step Raise afterMove
                in
                List.map2 (\( _, y0 ) ( _, y1 ) -> y0 - y1) (positions afterMove) (positions raised)
                    |> Expect.equal [ 8, 8 ]
        , test "two quick taps on a selected brick open the mode" <|
            \_ ->
                let
                    tapped =
                        oneBrick |> step (TapTimed (Time.millisToPosix 1000)) |> step (TapTimed (Time.millisToPosix 1300))
                in
                Expect.equal ( Just oneBrick.studio.selection, Nothing ) ( tapped.moveMode, tapped.lastTap )
        , test "two quick taps on different selections do not open the mode" <|
            \_ ->
                let
                    otherBrick =
                        Set.fromList (List.drop 1 brickIds)

                    tapped =
                        oneBrick
                            |> step (TapTimed (Time.millisToPosix 1000))
                            |> step (StudioMsg (Core.Select otherBrick))
                            |> step (TapTimed (Time.millisToPosix 1200))
                in
                tapped.moveMode
                    |> Expect.equal Nothing
        , test "two slow taps do not open the mode" <|
            \_ ->
                (oneBrick |> step (TapTimed (Time.millisToPosix 1000)) |> step (TapTimed (Time.millisToPosix 2000))).moveMode
                    |> Expect.equal Nothing
        , test "a double-tap with nothing selected does not open the mode" <|
            \_ ->
                let
                    tapped =
                        opened |> step (StudioMsg (Core.Select Set.empty)) |> step (TapTimed (Time.millisToPosix 1000)) |> step (TapTimed (Time.millisToPosix 1200))
                in
                tapped.moveMode
                    |> Expect.equal Nothing
        , test "the step toggle sets the step of the mode's moves" <|
            \_ ->
                (oneBrick |> step OpenMoveMode |> step (SetStepSize HalfStud)).stepSize
                    |> Expect.equal HalfStud
        ]


{-| The move from one position to another, rounded to whole LDU.
-}
delta : { x : Float, y : Float, z : Float } -> { x : Float, y : Float, z : Float } -> { x : Float, y : Float, z : Float }
delta from to =
    { x = toFloat (round (to.x - from.x)), y = toFloat (round (to.y - from.y)), z = toFloat (round (to.z - from.z)) }


{-| The 3001 bricks' positions, in id order: the whole position and its height
(LDraw y, rounded to whole LDU).
-}
positions : Build.Model -> List ( { x : Float, y : Float, z : Float }, Int )
positions model =
    Document.mainPlacements (Build.document model)
        |> List.filter (\p -> p.part == "3001.dat")
        |> List.sortBy .id
        |> List.map
            (\p ->
                let
                    r =
                        Mat4.toRecord p.matrix
                in
                ( { x = r.m14, y = r.m24, z = r.m34 }, round r.m24 )
            )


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
