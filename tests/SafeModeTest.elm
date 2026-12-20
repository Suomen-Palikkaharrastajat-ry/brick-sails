module SafeModeTest exposing (suite)

{-| The safe mode after a crash: when `main.js` finds that the previous page
did not end normally (`crash-guard.js`) it sends `Ports.safeModeChanged`, and
every voyage of that load draws its 3D canvas at `FrameGuard.safeModeScale`
at most, restarts included. Without it a voyage is drawn at full size.
-}

import Expect
import Game.FrameGuard as FrameGuard
import Game.Quality exposing (QualityTier(..))
import I18n exposing (Language(..))
import Main exposing (Flags, Model, Msg(..))
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Quality as Quality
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


run : List Msg -> Model
run msgs =
    List.foldl (\msg m -> Tuple.first (Main.update msg m)) (Tuple.first (Main.init flags)) msgs


ceilingOf : Model -> Maybe Float
ceilingOf model =
    Maybe.map (.frameGuard >> .ceiling) model.sailModel


voyage : SailModel
voyage =
    Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing { available = False, enabled = False } 800 600


near : Float -> Float -> Expect.Expectation
near expected actual =
    Expect.within (Expect.Absolute 1.0e-9) expected actual


safeModeCeiling : Float
safeModeCeiling =
    (Quality.settings Low).renderScaleCeiling


suite : Test
suite =
    describe "safe mode after a crash"
        [ test "a normal start sails at full size" <|
            \_ ->
                run [ StartSailing ] |> ceilingOf |> Expect.equal (Just 1)
        , test "after a crash every voyage is limited" <|
            \_ ->
                run [ SafeModeChanged True, StartSailing ]
                    |> ceilingOf
                    |> Maybe.withDefault 1
                    |> near safeModeCeiling
        , test "a voyage already on is limited at once" <|
            \_ ->
                run [ StartSailing, SafeModeChanged True ]
                    |> ceilingOf
                    |> Maybe.withDefault 1
                    |> near safeModeCeiling
        , test "the limit stays through a restart of the course" <|
            \_ ->
                Sail.setSafeMode True voyage
                    |> Sail.update RestartCourse
                    |> Tuple.first
                    |> .frameGuard
                    |> .ceiling
                    |> near safeModeCeiling
        , test "the canvas is drawn smaller in safe mode" <|
            \_ ->
                FrameGuard.scaled (Sail.setSafeMode True voyage).frameGuard 1000
                    |> Expect.equal (round (1000 * safeModeCeiling))
        , test "turning it off leaves a voyage as it is" <|
            \_ ->
                Sail.setSafeMode False voyage |> Expect.equal voyage
        ]
