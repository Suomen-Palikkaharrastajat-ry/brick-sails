module FourthFramingTest exposing (suite)

{-| Unit tests for the toggleable rule-of-fourths camera framing (`first`/`last`
fourth) in Brick Sails:

  - Default (`fourthFraming = False`) centers the ship horizontally at
    `width / 2` in `CannonPick.projectToScreen`;
  - With `fourthFraming = True`, points of interest on screen-right shift the
    ship to the first fourth (`width / 4`) in both landscape (`1280×720`) and
    portrait (`480×840`), and points of interest on screen-left shift it to the
    last fourth (`3 * width / 4`);
  - Active cannon shots (`setShootFocus`) and turning (`turnRate`) choose the
    opposite fourth to give clear look-ahead / line-of-fire space;
  - `Sail.setFourthFraming True` configures both Player 1 and Player 2 cameras
    in 2-player hot-seat voyages;
  - `Pages.Shipyard` renders `[data-testid="fourth-framing-toggle"]` in
    `config-controls-row`, `Main.ToggleFourthFraming` toggles `aria-pressed`,
    and `Main.StartSailing` carries `fourthFraming = True` into `SailModel`.

-}

import Dict
import Expect
import Game.Quality exposing (QualityMode(..), QualityTier(..))
import Html exposing (Html)
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Main exposing (Flags, Model, Msg(..))
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Pages.Sail as Sail exposing (SailModel)
import Pages.Shipyard as Shipyard
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.CameraRig as CameraRig exposing (Follow)
import Sails.CannonPick as CannonPick
import Sails.Editor as Editor
import Sails.I18n as T
import Sails.Types exposing (ViewMode(..))
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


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


shipyardViewOf : Model -> Html Msg
shipyardViewOf m =
    Shipyard.viewShipyard
        { boat = m.boat
        , mesh = Dict.get m.boat.name m.meshes
        , loading = Nothing
        , loadError = m.loadError
        , course = m.course
        , chart = m.chart
        , time = m.shipyardTime
        , audioMuted = m.audioMuted
        , viewportWidth = m.viewportWidth
        , viewportHeight = m.viewportHeight
        , roomCode = m.roomCodeInput
        , language = m.language
        , hulls = List.map (\b -> { id = b.id, name = b.id }) Editor.bases
        , canEditShip = False
        , selection = m.selection
        , difficulty = m.difficulty
        , seedText = m.seedText
        , seedEditing = m.seedEditing
        , hasSavedGame = m.savedGame /= Nothing
        , motionPaused = m.shipyardMotionPaused
        , helpOpen = m.shipyardHelpOpen
        , playMode = m.playMode
        , activeSlot = m.activeSlot
        , playerOneName = T.boatName m.language m.boat.name
        , playerTwoName = T.boatName m.language (Maybe.withDefault m.boat m.playerTwoBoat).name
        , fourthFraming = m.fourthFraming
        , pvpShooting = m.pvpShooting
        , dynamicSplit = m.dynamicSplit
        , unsinkableHull = m.unsinkableHull
        , freeBuilding = m.freeBuilding
        , qualityMode = m.qualityMode
        , effectiveQuality = Balanced
        , musicMuted = m.musicMuted
        , isFullscreen = m.isFullscreen
        , xboxConnected = False
        , xboxFocus = Just m.shipyardFocus
        , actions =
            { onStartSailing = StartSailing
            , onContinueSavedGame = ContinueSavedGame
            , onDeleteSavedGame = DeleteSavedGame
            , onJoinMultiplayer = JoinMultiplayer
            , onRoomCodeChanged = RoomCodeChanged
            , onScanRoomCode = ScanRoomCode
            , onToggleMute = ToggleMute
            , onStartBuild = StartBuild
            , onEditShip = EditShip
            , onPickBiome = PickBiome
            , onPickSeason = PickSeason
            , onPickWeather = PickWeather
            , onPickDifficulty = PickDifficulty
            , onEditSeed = EditSeed
            , onSeedInput = SeedTyped
            , onCommitSeed = CommitSeed
            , onCopyMapLink = CopyMapLink
            , onKeepFocus = NoOp
            , onToggleMotion = ToggleShipyardMotion
            , onToggleHelp = ToggleShipyardHelp
            , onSetPlayMode = SetPlayMode
            , onSelectPlayerSlot = SelectPlayerSlot
            , onToggleFourthFraming = ToggleFourthFraming
            , onTogglePvpShooting = TogglePvpShooting
            , onToggleDynamicSplit = ToggleDynamicSplit
            , onToggleUnsinkableHull = ToggleUnsinkableHull
            , onToggleFreeBuilding = ToggleFreeBuilding
            , onCycleQualityMode = CycleQualityMode
            , onToggleMusic = ToggleMusic
            , onToggleFullscreen = ToggleFullscreen
            }
        }


projectBoatX : Follow -> Int -> Int -> Vec3 -> Maybe Float
projectBoatX follow width height boatPos =
    CannonPick.projectToScreen (CameraRig.followView follow) width height boatPos
        |> Maybe.map .x


runFollow : Int -> Float -> Vec3 -> Float -> Maybe Vec3 -> Follow -> Follow
runFollow steps aspect boat heading hint startFollow =
    List.foldl
        (\_ acc -> CameraRig.stepFollowWithHint 0.05 aspect boat heading 5.0 Nothing hint acc)
        startFollow
        (List.range 1 steps)


suite : Test
suite =
    describe "Rule-of-fourths dynamic camera framing"
        [ describe "CameraRig situational fourth placement"
            [ test "default centered mode keeps the boat at width / 2" <|
                \_ ->
                    let
                        boat =
                            vec3 0 0 0

                        aspect =
                            1280.0 / 720.0

                        centered =
                            CameraRig.initFollow boat 0
                                |> runFollow 40 aspect boat 0 (Just (vec3 -40 0 20))
                    in
                    case projectBoatX centered 1280 720 boat of
                        Just sx ->
                            Expect.within (Expect.Absolute 20.0) 640.0 sx

                        Nothing ->
                            Expect.fail "expected boat to project on screen"
            , test "fourthFraming puts boat on first fourth when interest is right and last fourth when interest is left (landscape & portrait)" <|
                \_ ->
                    let
                        boat =
                            vec3 0 0 0

                        aspectLand =
                            1280.0 / 720.0

                        aspectPort =
                            480.0 / 840.0

                        interestRight =
                            vec3 -40 0 20

                        interestLeft =
                            vec3 40 0 20

                        landFirst =
                            CameraRig.initFollow boat 0
                                |> CameraRig.setFourthFraming True
                                |> runFollow 80 aspectLand boat 0 (Just interestRight)

                        landLast =
                            landFirst
                                |> runFollow 80 aspectLand boat 0 (Just interestLeft)

                        portFirst =
                            CameraRig.initFollow boat 0
                                |> CameraRig.setFourthFraming True
                                |> runFollow 80 aspectPort boat 0 (Just interestRight)
                    in
                    Expect.all
                        [ \_ ->
                            case projectBoatX landFirst 1280 720 boat of
                                Just sx ->
                                    Expect.within (Expect.Absolute 35.0) (1280.0 / 4.0) sx

                                Nothing ->
                                    Expect.fail "expected landscape first fourth projection"
                        , \_ ->
                            case projectBoatX landLast 1280 720 boat of
                                Just sx ->
                                    Expect.within (Expect.Absolute 35.0) (3.0 * 1280.0 / 4.0) sx

                                Nothing ->
                                    Expect.fail "expected landscape last fourth projection"
                        , \_ ->
                            case projectBoatX portFirst 480 840 boat of
                                Just sx ->
                                    Expect.within (Expect.Absolute 25.0) (480.0 / 4.0) sx

                                Nothing ->
                                    Expect.fail "expected portrait first fourth projection"
                        ]
                        ()
            , test "active cannon shots to right/left pick opposite fourths" <|
                \_ ->
                    let
                        boat =
                            vec3 0 0 0

                        aspect =
                            1280.0 / 720.0

                        stepShot : Float -> Follow
                        stepShot bearing =
                            List.foldl
                                (\_ acc -> CameraRig.stepFollowWithHint 0.05 aspect boat 0 5.0 Nothing Nothing acc)
                                (CameraRig.initFollow boat 0
                                    |> CameraRig.setFourthFraming True
                                    |> CameraRig.setShootFocus bearing 2.0
                                )
                                (List.range 1 30)

                        shotRight =
                            stepShot 270

                        shotLeft =
                            stepShot 90
                    in
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 0.01) 1.0 shotRight.fourthSide
                        , \_ -> Expect.within (Expect.Absolute 0.01) -1.0 shotLeft.fourthSide
                        ]
                        ()
            , test "turning picks look-ahead fourth when no interest hint dominates" <|
                \_ ->
                    let
                        boat =
                            vec3 0 0 0

                        aspect =
                            1280.0 / 720.0

                        turnLoop dirDeg =
                            List.foldl
                                (\i acc -> CameraRig.stepFollowWithHint 0.05 aspect boat (toFloat i * dirDeg) 6.0 Nothing Nothing acc)
                                (CameraRig.initFollow boat 0 |> CameraRig.setFourthFraming True)
                                (List.range 1 25)

                        turningLeft =
                            turnLoop 3.0

                        turningRight =
                            turnLoop -3.0
                    in
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 0.01) -1.0 turningLeft.fourthSide
                        , \_ -> Expect.within (Expect.Absolute 0.01) 1.0 turningRight.fourthSide
                        ]
                        ()
            ]
        , describe "Sail hot-seat and Shipyard integration"
            [ test "Sail.setFourthFraming True enables rule-of-fourths framing on both P1 and P2" <|
                \_ ->
                    let
                        hot =
                            Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing { available = False, enabled = False } 1280 720
                                |> Sail.enableHotSeat Boats.default
                                |> Sail.setFourthFraming True
                    in
                    Expect.all
                        [ \_ -> Expect.equal True hot.fourthFraming
                        , \_ -> Expect.equal True hot.follow.fourthFraming
                        , \_ -> Expect.equal (Just True) (Maybe.map (.follow >> .fourthFraming) hot.player2)
                        ]
                        ()
            , test "Shipyard toggles fourth-framing button in config controls and applies it on StartSailing" <|
                \_ ->
                    let
                        m0 =
                            Tuple.first (Main.init flags)

                        ( mToggled, _ ) =
                            Main.update ToggleFourthFraming m0

                        ( mSailing, _ ) =
                            Main.update StartSailing mToggled
                    in
                    Expect.all
                        [ \_ -> Expect.equal False m0.fourthFraming
                        , \_ -> Expect.equal True mToggled.fourthFraming
                        , \_ ->
                            Query.fromHtml (shipyardViewOf m0)
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "config-controls-row") ]
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "fourth-framing-toggle") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "aria-pressed" "false"), Selector.tag "svg" ]
                        , \_ ->
                            Query.fromHtml (shipyardViewOf mToggled)
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "fourth-framing-toggle") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "aria-pressed" "true") ]
                        , \_ -> Expect.equal ViewSailing mSailing.viewMode
                        , \_ -> Expect.equal (Just True) (Maybe.map .fourthFraming mSailing.sailModel)
                        ]
                        ()
            ]
        ]
