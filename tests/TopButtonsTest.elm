module TopButtonsTest exposing (suite)

{-| The HUD's top-right mute and help buttons toggle once per tap: on `click`
only, with no `pointerdown` handler that would send the toggle a second time
(mute flipped straight back). The ? and H keys also open the HUD help
(`RoomHudTest`). The open help closes on a tap on its backdrop, not on a tap
inside its panel, and lists the land party's buttons, walk keys, harbour
trading, plot building and mobile tilt sail control. The Shipyard header also
has a `?` help button that opens the Shipyard help modal.
-}

import Expect
import Game.MapParams as MapParams
import Game.Quality exposing (QualityMode(..), QualityTier(..))
import Html exposing (Html)
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Json.Encode as Encode
import Pages.Shipyard as Shipyard
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Chart as Chart
import Sails.Difficulty as Difficulty
import Sails.HUD as HUD
import Sails.Hull as Hull
import Sails.I18n as T
import Sails.Physics as Physics
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


type Msg
    = Mute
    | Music
    | Help
    | Other


hudConfig : Bool -> HUD.HudConfig Msg
hudConfig showHelp =
    let
        course =
            Archipelago.defaultCourse
    in
    { progress = Physics.initProgress course
    , course = course
    , state = Physics.initSailingState course
    , cameraYaw = 0
    , cannonReady = True
    , touchShoot = False
    , audioMuted = False
    , musicMuted = False
    , tilt = { available = False, enabled = False }
    , toast = Nothing
    , sailLevel = Physics.defaultSailLevel
    , wind = course.wind
    , weather = Nothing
    , flash = 0
    , hull = Hull.fresh
    , hazards = { rocks = False, pounding = False }
    , language = En
    , isMobile = False
    , canAnchor = False
    , isAnchored = False
    , canLand = False
    , ashore = False
    , showHelp = showHelp
    , room = Nothing
    , canTrade = False
    , tradeModal = Nothing
    , canBuildPlot = Nothing
    , xboxConnected = False
    , tradeCursor = 0
    , actions =
        { onSteer = \_ _ -> Other
        , onRaiseSail = Other
        , onLowerSail = Other
        , onToggleMute = Mute
        , onToggleMusic = Music
        , onToggleHelp = Help
        , onRestart = Other
        , onExit = Other
        , onDropAnchor = Other
        , onFire = Other
        , onLandParty = Other
        , onReturnToShip = Other
        , onWalk = \_ -> Other
        , onOpenTrade = Other
        , onCloseTrade = Other
        , onConfirmDefaultTrade = Other
        , onBuyGood = \_ -> Other
        , onSellGood = \_ -> Other
        , onBuildPlot = Other
        }
    }


button : String -> Query.Single Msg
button id =
    Query.fromHtml (HUD.viewHud (hudConfig False))
        |> Query.find [ Selector.attribute (Attr.attribute "data-testid" id) ]


pointerDown : ( String, Encode.Value )
pointerDown =
    Event.custom "pointerdown"
        (Encode.object
            [ ( "clientX", Encode.float 10 )
            , ( "clientY", Encode.float 10 )
            , ( "pointerType", Encode.string "touch" )
            ]
        )


suite : Test
suite =
    describe "HUD top-right buttons"
        [ test "mute toggles on click" <|
            \_ ->
                button "hud-mute"
                    |> Event.simulate Event.click
                    |> Event.expect Mute
        , test "mute has no pointerdown toggle to undo the click" <|
            \_ ->
                button "hud-mute"
                    |> Event.simulate pointerDown
                    |> Event.toResult
                    |> Expect.err
        , test "the music button is top-right, its own test id, and toggles on click" <|
            \_ ->
                Query.fromHtml (HUD.viewHud (hudConfig False))
                    |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "hud-top-right") ]
                    |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "hud-music-mute") ]
                    |> Event.simulate Event.click
                    |> Event.expect Music
        , test "the music button is not in the top-left group" <|
            \_ ->
                Query.fromHtml (HUD.viewHud (hudConfig False))
                    |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "hud-top-left") ]
                    |> Query.findAll [ Selector.attribute (Attr.attribute "data-testid" "hud-music-mute") ]
                    |> Query.count (Expect.equal 0)
        , test "the music button labels say music off and on, in both languages" <|
            \_ ->
                [ T.musicLabel En False, T.musicLabel En True, T.musicLabel Fi False, T.musicLabel Fi True ]
                    |> Expect.equal [ "Music off", "Music on", "Musiikki pois", "Musiikki päälle" ]
        , test "the help button is top-right and toggles on click" <|
            \_ ->
                Query.fromHtml (HUD.viewHud (hudConfig False))
                    |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "hud-top-right") ]
                    |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "hud-help") ]
                    |> Event.simulate Event.click
                    |> Event.expect Help
        , test "the help button has no pointerdown toggle" <|
            \_ ->
                button "hud-help"
                    |> Event.simulate pointerDown
                    |> Event.toResult
                    |> Expect.err
        , describe "The open help"
            [ test "a click on the backdrop closes it" <|
                \_ ->
                    helpPart "help-backdrop"
                        |> Event.simulate Event.click
                        |> Event.expect Help
            , test "a click on the panel does not close it" <|
                \_ ->
                    helpPart "help-panel"
                        |> Event.simulate Event.click
                        |> Event.toResult
                        |> Expect.err
            , test "the panel is not inside the backdrop, so its clicks never reach the backdrop's" <|
                \_ ->
                    helpPart "help-backdrop"
                        |> Query.findAll [ Selector.attribute (Attr.attribute "data-testid" "help-panel") ]
                        |> Query.count (Expect.equal 0)
            , test "the panel's close button closes it" <|
                \_ ->
                    helpPart "help-panel"
                        |> Query.find [ Selector.tag "button" ]
                        |> Event.simulate Event.click
                        |> Event.expect Help
            , test "the panel's close button is an icon named by its aria-label" <|
                \_ ->
                    helpPart "help-close"
                        |> Query.has [ Selector.attribute (Attr.attribute "aria-label" "Close"), Selector.attribute (Attr.title "Close"), Selector.tag "svg" ]
            , test "the help lists the land party's buttons" <|
                \_ ->
                    helpPart "help-land-party"
                        |> Query.has [ Selector.text "At anchor beside an island: press L or Land party to send the crew ashore, or L / Return to ship to return" ]
            , test "the Finnish help quotes the land party's button labels" <|
                \_ ->
                    T.landPartyHelp Fi
                        |> Expect.equal "Ankkurissa saaren vieressä: L tai ”Maihinnousu” vie miehistön maihin, ja L tai ”Takaisin laivaan” palauttaa sen laivaan"
            , test "the help lists the walk keys ashore" <|
                \_ ->
                    helpPart "help-walk-keys"
                        |> Query.has [ Selector.text "Ashore: W / S or Up / Down to walk, A / D or Left / Right to turn" ]
            , test "desktop help lists harbour trading, plot building and extra keys, hiding mobile tilt" <|
                \_ ->
                    let
                        baseCfg =
                            hudConfig True

                        desktopPanel =
                            Query.fromHtml (HUD.viewHud { baseCfg | isMobile = False })
                    in
                    Expect.all
                        [ \_ ->
                            helpPart "help-harbour-trade"
                                |> Query.has [ Selector.text (T.harbourTradeHelp En) ]
                        , \_ ->
                            helpPart "help-plot-build"
                                |> Query.has [ Selector.text (T.plotBuildHelp En) ]
                        , \_ ->
                            helpPart "help-extra-keys"
                                |> Query.has [ Selector.text (T.extraKeysHelp En) ]
                        , \_ ->
                            desktopPanel
                                |> Query.findAll [ Selector.attribute (Attr.attribute "data-testid" "help-tilt-sail") ]
                                |> Query.count (Expect.equal 0)
                        ]
                        ()
            , test "mobile help shows tilt sail control and hides desktop key rows" <|
                \_ ->
                    let
                        baseCfg =
                            hudConfig True

                        mobilePanel =
                            Query.fromHtml (HUD.viewHud { baseCfg | isMobile = True })
                    in
                    Expect.all
                        [ \_ ->
                            mobilePanel
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "help-tilt-sail") ]
                                |> Query.has [ Selector.text (T.tiltSailHelp En) ]
                        , \_ ->
                            mobilePanel
                                |> Query.findAll [ Selector.attribute (Attr.attribute "data-testid" "help-walk-keys") ]
                                |> Query.count (Expect.equal 0)
                        , \_ ->
                            mobilePanel
                                |> Query.findAll [ Selector.attribute (Attr.attribute "data-testid" "help-extra-keys") ]
                                |> Query.count (Expect.equal 0)
                        ]
                        ()
            ]
        , describe "Shipyard help button and modal"
            [ test "the shipyard header has a help button that toggles help" <|
                \_ ->
                    Query.fromHtml (shipyardView False)
                        |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "header-navbar") ]
                        |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "shipyard-help") ]
                        |> Event.simulate Event.click
                        |> Event.expect Help
            , test "the open shipyard help lists ships, map, multiplayer and continuing" <|
                \_ ->
                    let
                        view =
                            Query.fromHtml (shipyardView True)
                    in
                    Expect.all
                        [ \_ -> view |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "shipyard-help-ships") ] |> Query.has [ Selector.text (T.shipyardShipsHelp En) ]
                        , \_ -> view |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "shipyard-help-map") ] |> Query.has [ Selector.text (T.shipyardMapHelp En) ]
                        , \_ -> view |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "shipyard-help-multiplayer") ] |> Query.has [ Selector.text (T.shipyardMultiplayerHelp En) ]
                        , \_ -> view |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "shipyard-help-continue") ] |> Query.has [ Selector.text (T.shipyardContinueHelp En) ]
                        , \_ -> view |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "shipyard-help-close") ] |> Event.simulate Event.click |> Event.expect Help
                        ]
                        ()
            ]
        ]


shipyardView : Bool -> Html Msg
shipyardView helpOpen =
    Shipyard.viewShipyard
        { boat = Boats.default
        , mesh = Nothing
        , loading = Nothing
        , loadError = Nothing
        , course = Archipelago.defaultCourse
        , chart = Chart.fromMap Archipelago.defaultCourse.map
        , time = 0
        , audioMuted = False
        , viewportWidth = 390
        , viewportHeight = 844
        , roomCode = ""
        , language = En
        , hulls = []
        , canEditShip = True
        , selection = MapParams.anySelection
        , difficulty = Difficulty.default
        , seedText = "1"
        , seedEditing = False
        , hasSavedGame = False
        , motionPaused = False
        , helpOpen = helpOpen
        , playMode = Shipyard.SoloPlay
        , activeSlot = Shipyard.SlotPlayer1
        , playerOneName = "Sloop"
        , playerTwoName = "Sloop"
        , fourthFraming = False
        , pvpShooting = True
        , dynamicSplit = True
        , unsinkableHull = False
        , freeBuilding = False
        , qualityMode = Auto
        , effectiveQuality = Balanced
        , musicMuted = False
        , isFullscreen = False
        , xboxConnected = False
        , xboxFocus = Nothing
        , actions =
            { onStartSailing = Other
            , onContinueSavedGame = Other
            , onDeleteSavedGame = Other
            , onJoinMultiplayer = \_ -> Other
            , onRoomCodeChanged = \_ -> Other
            , onScanRoomCode = Other
            , onToggleMute = Mute
            , onStartBuild = \_ -> Other
            , onEditShip = Other
            , onPickBiome = \_ -> Other
            , onPickSeason = \_ -> Other
            , onPickWeather = \_ -> Other
            , onPickDifficulty = \_ -> Other
            , onEditSeed = Other
            , onSeedInput = \_ -> Other
            , onCommitSeed = Other
            , onCopyMapLink = Other
            , onKeepFocus = Other
            , onToggleMotion = Other
            , onToggleHelp = Help
            , onSetPlayMode = \_ -> Other
            , onSelectPlayerSlot = \_ -> Other
            , onToggleFourthFraming = Other
            , onTogglePvpShooting = Other
            , onToggleDynamicSplit = Other
            , onToggleUnsinkableHull = Other
            , onToggleFreeBuilding = Other
            , onCycleQualityMode = Other
            , onToggleMusic = Other
            , onToggleFullscreen = Other
            }
        }


helpPart : String -> Query.Single Msg
helpPart id =
    Query.fromHtml (HUD.viewHud (hudConfig True))
        |> Query.find [ Selector.attribute (Attr.attribute "data-testid" id) ]
