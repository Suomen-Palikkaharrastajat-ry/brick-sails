module ThirdFramingTest exposing (suite)

{-| Unit tests for the toggleable rule-of-thirds camera framing (`first`/`last`
third) in Brick Sails:

  - Default (`thirdFraming = False`) centers the ship horizontally at
    `width / 2` in `CannonPick.projectToScreen`;
  - With `thirdFraming = True`, points of interest on screen-right shift the
    ship to the first third (`width / 3`) in both landscape (`1280×720`) and
    portrait (`480×840`), and points of interest on screen-left shift it to the
    last third (`2 * width / 3`);
  - Active cannon shots (`setShootFocus`) and turning (`turnRate`) choose the
    opposite third to give clear look-ahead / line-of-fire space;
  - `Sail.setThirdFraming True` configures both Player 1 and Player 2 cameras
    in 2-player hot-seat voyages;
  - `Pages.Shipyard` renders `[data-testid="third-framing-toggle"]` at the end
    of `crew-controls-row`, `Main.ToggleThirdFraming` toggles `aria-pressed`,
    and `Main.StartSailing` carries `thirdFraming = True` into `SailModel`.

-}

import Dict
import Expect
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
        , thirdFraming = m.thirdFraming
        , isFullscreen = m.isFullscreen
        , xboxConnected = False
        , xboxFocus = Just m.shipyardFocus
        , actions =
            { onStartSailing = StartSailing
            , onContinueSavedGame = ContinueSavedGame
            , onDeleteSavedGame = DeleteSavedGame
            , onStartHostMultiplayer = StartHostMultiplayer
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
            , onToggleThirdFraming = ToggleThirdFraming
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
    describe "Rule-of-thirds dynamic camera framing"
        [ describe "CameraRig situational third placement"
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
            , test "thirdFraming puts boat on first third when interest is right and last third when interest is left (landscape & portrait)" <|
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
                                |> CameraRig.setThirdFraming True
                                |> runFollow 80 aspectLand boat 0 (Just interestRight)

                        landLast =
                            landFirst
                                |> runFollow 80 aspectLand boat 0 (Just interestLeft)

                        portFirst =
                            CameraRig.initFollow boat 0
                                |> CameraRig.setThirdFraming True
                                |> runFollow 80 aspectPort boat 0 (Just interestRight)
                    in
                    Expect.all
                        [ \_ ->
                            case projectBoatX landFirst 1280 720 boat of
                                Just sx ->
                                    Expect.within (Expect.Absolute 35.0) (1280.0 / 3.0) sx

                                Nothing ->
                                    Expect.fail "expected landscape first third projection"
                        , \_ ->
                            case projectBoatX landLast 1280 720 boat of
                                Just sx ->
                                    Expect.within (Expect.Absolute 35.0) (2.0 * 1280.0 / 3.0) sx

                                Nothing ->
                                    Expect.fail "expected landscape last third projection"
                        , \_ ->
                            case projectBoatX portFirst 480 840 boat of
                                Just sx ->
                                    Expect.within (Expect.Absolute 25.0) (480.0 / 3.0) sx

                                Nothing ->
                                    Expect.fail "expected portrait first third projection"
                        ]
                        ()
            , test "active cannon shots to right/left pick opposite thirds" <|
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
                                    |> CameraRig.setThirdFraming True
                                    |> CameraRig.setShootFocus bearing 2.0
                                )
                                (List.range 1 30)

                        shotRight =
                            stepShot 270

                        shotLeft =
                            stepShot 90
                    in
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 0.01) 1.0 shotRight.thirdSide
                        , \_ -> Expect.within (Expect.Absolute 0.01) -1.0 shotLeft.thirdSide
                        ]
                        ()
            , test "turning picks look-ahead third when no interest hint dominates" <|
                \_ ->
                    let
                        boat =
                            vec3 0 0 0

                        aspect =
                            1280.0 / 720.0

                        turnLoop dirDeg =
                            List.foldl
                                (\i acc -> CameraRig.stepFollowWithHint 0.05 aspect boat (toFloat i * dirDeg) 6.0 Nothing Nothing acc)
                                (CameraRig.initFollow boat 0 |> CameraRig.setThirdFraming True)
                                (List.range 1 25)

                        turningLeft =
                            turnLoop 3.0

                        turningRight =
                            turnLoop -3.0
                    in
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 0.01) -1.0 turningLeft.thirdSide
                        , \_ -> Expect.within (Expect.Absolute 0.01) 1.0 turningRight.thirdSide
                        ]
                        ()
            ]
        , describe "Sail hot-seat and Shipyard integration"
            [ test "Sail.setThirdFraming True enables rule-of-thirds framing on both P1 and P2" <|
                \_ ->
                    let
                        hot =
                            Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing { available = False, enabled = False } 1280 720
                                |> Sail.enableHotSeat Boats.default
                                |> Sail.setThirdFraming True
                    in
                    Expect.all
                        [ \_ -> Expect.equal True hot.thirdFraming
                        , \_ -> Expect.equal True hot.follow.thirdFraming
                        , \_ -> Expect.equal (Just True) (Maybe.map (.follow >> .thirdFraming) hot.player2)
                        ]
                        ()
            , test "Shipyard toggles third-framing button in config controls and applies it on StartSailing" <|
                \_ ->
                    let
                        m0 =
                            Tuple.first (Main.init flags)

                        ( mToggled, _ ) =
                            Main.update ToggleThirdFraming m0

                        ( mSailing, _ ) =
                            Main.update StartSailing mToggled
                    in
                    Expect.all
                        [ \_ -> Expect.equal False m0.thirdFraming
                        , \_ -> Expect.equal True mToggled.thirdFraming
                        , \_ ->
                            Query.fromHtml (shipyardViewOf m0)
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "config-controls-row") ]
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "third-framing-toggle") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "aria-pressed" "false"), Selector.tag "svg" ]
                        , \_ ->
                            Query.fromHtml (shipyardViewOf mToggled)
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "third-framing-toggle") ]
                                |> Query.has [ Selector.attribute (Attr.attribute "aria-pressed" "true") ]
                        , \_ -> Expect.equal ViewSailing mSailing.viewMode
                        , \_ -> Expect.equal (Just True) (Maybe.map .thirdFraming mSailing.sailModel)
                        ]
                        ()
            ]
        ]
