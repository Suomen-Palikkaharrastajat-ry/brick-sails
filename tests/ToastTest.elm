module ToastTest exposing (suite)

{-| Unit tests verifying the iconized Sailing HUD toast badges (`Sails.Toast`):

  - All 23 gameplay/combat/change-of-host toasts render in `"icon"` mode (`data-toast-mode="icon"`)
    with SVG icons, compact numeric values where appropriate, and complete
    accessible Finnish & English `aria-label` text;
  - The 4 rare system recovery and network error toasts render in `"text"` mode
    (`data-toast-mode="text"`) with both an SVG icon and visible text;
  - `Sails.HUD.viewHud` hosts `hud-toast` inside the `role="status"` /
    `aria-live="polite"` live region;
  - toasts size their text (`hud-toast-text`) and icons (`hud-icon`) to the
    view, whose HUD root is the `hud-scope`.

-}

import Expect
import FeatherIcons
import Game.HudScale as HudScale
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Sails.Archipelago as Archipelago
import Sails.HUD as HUD
import Sails.Hull as Hull
import Sails.I18n as T
import Sails.Physics as Physics
import Sails.Toast as Toast exposing (Toast(..))
import Sails.Types exposing (Faction(..))
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


iconToasts : List Toast
iconToasts =
    [ AnchorDropped
    , AnchorWeighed
    , HarbourDocked 2 5 20
    , TreasureFound 25
    , CannonHit
    , HullDamaged 60
    , ReefScrape
    , FactionSunk Pirates 10
    , PeacefulSunk 20
    , FactionBoarding BlueCoats 10
    , HarbourSmashed
    , GhostShipAppeared
    , GhostShipBanished
    , Shipwrecked
    , BandLanded RedCoats
    , PartyCaught 15
    , StandardSeized BlueCoats
    , StandardDropped RedCoats
    , StandardRepatriated Pirates
    , PlotBusy
    , NowHosting "CREW42"
    , NewHost "Sailor 2"
    , RejoinedCrew "Sailor 2"
    ]


textToasts : List Toast
textToasts =
    [ ResumedVoyage
    , GraphicsRestoring
    , GraphicsFailed
    , NetworkError "Room disconnected"
    ]


sampleHud : Maybe Toast -> HUD.HudConfig ()
sampleHud maybeToast =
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
    , toast = maybeToast
    , sailLevel = 2
    , wind = { direction = 0, speed = 8 }
    , weather = Nothing
    , flash = 0
    , hull = Hull.fresh
    , hazards = { rocks = False, pounding = False }
    , language = Fi
    , isMobile = False
    , canAnchor = False
    , isAnchored = False
    , canLand = False
    , ashore = False
    , showHelp = False
    , room = Nothing
    , canTrade = False
    , tradeModal = Nothing
    , canBuildPlot = Nothing
    , xboxConnected = False
    , tradeCursor = 0
    , actions =
        { onSteer = \_ _ -> ()
        , onRaiseSail = ()
        , onLowerSail = ()
        , onToggleMute = ()
        , onToggleMusic = ()
        , onToggleHelp = ()
        , onRestart = ()
        , onExit = ()
        , onDropAnchor = ()
        , onFire = ()
        , onLandParty = ()
        , onReturnToShip = ()
        , onWalk = \_ -> ()
        , onOpenTrade = ()
        , onCloseTrade = ()
        , onConfirmDefaultTrade = ()
        , onBuyGood = \_ -> ()
        , onSellGood = \_ -> ()
        , onBuildPlot = ()
        }
    }


suite : Test
suite =
    describe "Sails.Toast iconized badges & accessible labels"
        [ test "all 23 gameplay and change-of-host toasts render as icon badges with SVG icons and localized Finnish & English aria-labels" <|
            \_ ->
                Expect.all
                    (iconToasts
                        |> List.map
                            (\toast ->
                                \_ ->
                                    let
                                        fiLabel =
                                            Toast.label Fi toast

                                        enLabel =
                                            Toast.label En toast
                                    in
                                    Query.fromHtml (Toast.view Fi toast)
                                        |> Expect.all
                                            [ \_ -> Expect.equal True (Toast.isIconized toast)
                                            , \_ -> Expect.equal False (String.isEmpty fiLabel)
                                            , \_ -> Expect.equal False (String.isEmpty enLabel)
                                            , Query.has
                                                [ Selector.attribute (Attr.attribute "data-testid" "hud-toast")
                                                , Selector.attribute (Attr.attribute "data-toast-kind" (Toast.kindKey toast))
                                                , Selector.attribute (Attr.attribute "data-toast-mode" "icon")
                                                , Selector.attribute (Attr.attribute "aria-label" fiLabel)
                                                , Selector.tag "svg"
                                                ]
                                            ]
                            )
                    )
                    ()
        , test "system and error toasts render in text mode with icon and visible copy" <|
            \_ ->
                Expect.all
                    (textToasts
                        |> List.map
                            (\toast ->
                                \_ ->
                                    let
                                        enLabel =
                                            Toast.label En toast
                                    in
                                    Query.fromHtml (Toast.view En toast)
                                        |> Expect.all
                                            [ \_ -> Expect.equal False (Toast.isIconized toast)
                                            , Query.has
                                                [ Selector.attribute (Attr.attribute "data-testid" "hud-toast")
                                                , Selector.attribute (Attr.attribute "data-toast-kind" (Toast.kindKey toast))
                                                , Selector.attribute (Attr.attribute "data-toast-mode" "text")
                                                , Selector.attribute (Attr.attribute "aria-label" enLabel)
                                                , Selector.tag "svg"
                                                , Selector.text enLabel
                                                ]
                                            ]
                            )
                    )
                    ()
        , test "icon toasts include concise numeric counters and suppress -0 coin loss when party purse is empty" <|
            \_ ->
                let
                    docked =
                        Query.fromHtml (Toast.view En (HarbourDocked 2 5 20))

                    damaged =
                        Query.fromHtml (Toast.view En (HullDamaged 60))

                    peaceful =
                        Query.fromHtml (Toast.view En (PeacefulSunk 20))

                    emptyCaught =
                        Query.fromHtml (Toast.view En (PartyCaught 0))
                in
                Expect.all
                    [ \_ -> docked |> Query.has [ Selector.text "2/5", Selector.text "+20" ]
                    , \_ -> damaged |> Query.has [ Selector.text "60%" ]
                    , \_ -> peaceful |> Query.has [ Selector.text "-20" ]
                    , \_ -> emptyCaught |> Query.findAll [ Selector.text "-0" ] |> Query.count (Expect.equal 0)
                    ]
                    ()
        , test "every toast's text and icons scale with the view (hud-toast-text, hud-icon)" <|
            \_ ->
                Expect.all
                    ((iconToasts ++ textToasts)
                        |> List.map
                            (\toast ->
                                \_ ->
                                    Query.fromHtml (Toast.view En toast)
                                        |> Query.has [ Selector.class "hud-toast-text" ]
                            )
                    )
                    ()
        , -- elm-test's selectors do not match an SVG's class attribute, so
          -- the icons are compared with `Game.HudScale.icon`'s (`hud-icon`).
          test "toast icons are hud-icon, sized to the toast's text" <|
            \_ ->
                Query.fromHtml (Toast.view En AnchorDropped)
                    |> Query.contains
                        [ HudScale.icon "text-brand-yellow" FeatherIcons.anchor
                        , HudScale.icon "text-sky-300" FeatherIcons.arrowDown
                        ]
        , test "the HUD root is the view's hud-scope, so toasts size to the view" <|
            \_ ->
                Query.fromHtml (HUD.viewHud (sampleHud (Just CannonHit)))
                    |> Query.has
                        [ Selector.attribute (Attr.attribute "data-testid" "hud-overlay")
                        , Selector.classes [ "hud-scope", "absolute", "inset-0", "pointer-events-none" ]
                        ]
        , test "HUD live region renders iconized toast inside role=status" <|
            \_ ->
                Query.fromHtml (HUD.viewHud (sampleHud (Just (TreasureFound 25))))
                    |> Query.find [ Selector.attribute (Attr.attribute "role" "status") ]
                    |> Query.has
                        [ Selector.attribute (Attr.attribute "aria-live" "polite")
                        , Selector.attribute (Attr.attribute "data-testid" "hud-toast")
                        , Selector.attribute (Attr.attribute "data-toast-kind" "treasure-found")
                        , Selector.attribute (Attr.attribute "aria-label" (T.treasureToast Fi 25))
                        ]
        ]
