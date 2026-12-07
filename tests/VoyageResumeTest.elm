module VoyageResumeTest exposing (suite)

{-| Resuming a voyage after a browser crash (`Main`): the snapshot the browser
kept before the crash (`VoyageSnapshotFound`) is resumed by the next start of
the same course, only once, and never on another course. A snapshot that
cannot be read is not kept.
-}

import Expect
import I18n exposing (Language(..))
import Main exposing (Flags, Model, Msg(..))
import Sails.Difficulty exposing (Difficulty(..))
import Sails.I18n as SailsI18n
import Sails.Toast as Toast
import Sails.Trading as Trading
import Sails.VoyageSnapshot as VoyageSnapshot exposing (VoyageSnapshot)
import Test exposing (Test, describe, test)


flags : Flags
flags =
    { savedAudioMuted = True
    , savedLeaderboardJson = ""
    , ldrawBase = "https://catalog.palikkaharrastajat.fi/raw"
    , ldrawFallbackBase = "https://catalog.palikkaharrastajat.fi/raw"
    , initialHash = ""
    , predecodedInitialBytes = Nothing
    , language = "en"
    , supportsPointerEvents = True
    , baseUrl = "https://ohoi.palikkaharrastajat.fi/"
    , reducedMotion = False
    }


initial : Model
initial =
    Tuple.first (Main.init flags)


run : List Msg -> Model
run msgs =
    List.foldl (\msg m -> Tuple.first (Main.update msg m)) initial msgs


courseId : String
courseId =
    initial.course.id


snapshotOf : String -> VoyageSnapshot
snapshotOf course =
    { courseId = course
    , simTime = 42.5
    , x = 1
    , y = 2
    , z = 3
    , heading = 90
    , speed = 4
    , hullHealth = 50
    , sailLevel = 1
    , anchored = False
    , harboursVisited = []
    , elapsedSeconds = 42.5
    , treasureFound = []
    , shipsSunk = 0
    , coins = 2
    , difficulty = Hostile
    , builtPlots = []
    , trading = Trading.empty
    }


found : String -> Msg
found course =
    VoyageSnapshotFound (VoyageSnapshot.toJsonString (snapshotOf course))


{-| The voyage clock of the sailing page, if a voyage is on.
-}
sailClock : Model -> Maybe Float
sailClock model =
    Maybe.map .simTime model.sailModel


suite : Test
suite =
    describe "resuming a voyage after a crash"
        [ test "the next start of the same course resumes the saved voyage" <|
            \_ ->
                run [ found courseId, StartSailing ]
                    |> sailClock
                    |> Expect.equal (Just 42.5)
        , test "the resumed snapshot is consumed at the start" <|
            \_ ->
                run [ found courseId, StartSailing ]
                    |> .pendingSnapshot
                    |> Expect.equal Nothing
        , test "a resumed voyage says so with a toast" <|
            \_ ->
                run [ found courseId, StartSailing ]
                    |> .sailModel
                    |> Maybe.andThen .toast
                    |> Maybe.map (Tuple.first >> Toast.label En)
                    |> Expect.equal (Just (SailsI18n.resumedVoyageToast En))
        , test "a snapshot of another course is not resumed and is kept" <|
            \_ ->
                let
                    model =
                        run [ found "another-course", StartSailing ]
                in
                ( sailClock model, Maybe.map .courseId model.pendingSnapshot )
                    |> Expect.equal ( Just 0, Just "another-course" )
        , test "a resumed snapshot is not resumed again by a later start" <|
            \_ ->
                run [ found courseId, StartSailing, ReturnToShipyard, StartSailing ]
                    |> sailClock
                    |> Expect.equal (Just 0)
        , test "a snapshot that cannot be read is not kept" <|
            \_ ->
                run [ VoyageSnapshotFound "{ not a voyage", StartSailing ]
                    |> .pendingSnapshot
                    |> Expect.equal Nothing
        , test "without a snapshot a start is fresh" <|
            \_ ->
                run [ StartSailing ]
                    |> sailClock
                    |> Expect.equal (Just 0)
        ]
