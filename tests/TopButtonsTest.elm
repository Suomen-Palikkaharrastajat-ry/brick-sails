module TopButtonsTest exposing (suite)

{-| The HUD's top-right mute button toggles once per tap: on `click` only,
with no `pointerdown` handler that would send the toggle a second time
(mute flipped straight back). There is no help button; the ? and H keys
open the help (`RoomHudTest`). The open help closes on a tap on its
backdrop, not on a tap inside its panel, and lists the land party's buttons
and walk keys.
-}

import Expect
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Json.Encode as Encode
import Sails.Archipelago as Archipelago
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
    , canAnchor = False
    , isAnchored = False
    , canLand = False
    , ashore = False
    , showHelp = showHelp
    , room = Nothing
    , canTrade = False
    , tradeModal = Nothing
    , canBuildPlot = Nothing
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
        , test "there is no help button: the ? and H keys open the help" <|
            \_ ->
                Query.fromHtml (HUD.viewHud (hudConfig False))
                    |> Query.findAll [ Selector.attribute (Attr.attribute "data-testid" "hud-help") ]
                    |> Query.count (Expect.equal 0)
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
                        |> Query.has [ Selector.text "At anchor beside an island: Land party sends the crew ashore, Return to ship brings it back" ]
            , test "the Finnish help quotes the land party's button labels" <|
                \_ ->
                    T.landPartyHelp Fi
                        |> Expect.equal "Ankkurissa saaren vieressä ”Maihinnousu” vie miehistön maihin ja ”Takaisin laivaan” palauttaa sen laivaan"
            , test "the help lists the walk keys ashore" <|
                \_ ->
                    helpPart "help-walk-keys"
                        |> Query.has [ Selector.text "Ashore: W / S or Up / Down to walk, A / D or Left / Right to turn" ]
            ]
        ]


helpPart : String -> Query.Single Msg
helpPart id =
    Query.fromHtml (HUD.viewHud (hudConfig True))
        |> Query.find [ Selector.attribute (Attr.attribute "data-testid" id) ]
