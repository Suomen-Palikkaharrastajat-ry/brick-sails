module Sails.I18n exposing
    ( Lang
    , allPhrases
    , alwaysSplitLabel
    , anchorDroppedToast
    , anchorWeighedToast
    , backToBoats
    , bandLandedToast
    , biomeName
    , blueCoatsName
    , boatName
    , brickCostHint
    , bricksReadyLabel
    , buildControlsHelp
    , buildGamepadHelp
    , buildHelpTitle
    , buildHistoryAge
    , buildHistoryCurrent
    , buildHistoryEmpty
    , buildHistoryHeading
    , buildHistoryParts
    , buildHistoryRestored
    , buildOwnShip
    , buildPlotButton
    , buildPlotModeHelp
    , buildShipModeHelp
    , byChance
    , cannonKeyBadge
    , citadelName
    , clipboardDenied
    , clipboardEmpty
    , clipboardUnavailable
    , closeDialog
    , coinsGained
    , coinsLabel
    , coinsScoreLabel
    , configHeading
    , connectionHostLost
    , connectionLabels
    , connectionMigrating
    , connectionReconnecting
    , continueSavedGame
    , continueSolo
    , controlsTitle
    , copyButton
    , copyLink
    , copyRoomLink
    , copyShareLink
    , crewHeading
    , crewHeadline
    , crewTimeLabel
    , crewVisualLabel
    , crewWaiting
    , deleteSavedGame
    , difficultyLabel
    , difficultyName
    , dropAnchor
    , dynamicSplitLabel
    , editSeed
    , editShipButton
    , exitFullscreenLabel
    , extraKeysHelp
    , factionBoardingToast
    , factionName
    , factionSunkToast
    , finalTimeLabel
    , finishToast
    , fireButton
    , fireTitle
    , fourthFramingLabel
    , fourthFramingOffLabel
    , freeBuildingLabel
    , fromFlag
    , fullscreenLabel
    , gamepadHelp
    , ghostShipAppearedToast
    , ghostShipBanishedToast
    , goBanner
    , goodName
    , graphicsFailed
    , graphicsRestoring
    , groupDisabledLabel
    , groupLockedLabel
    , groupOpenLabel
    , harbourSmashedToast
    , harbourToast
    , harbourTradeHelp
    , headline
    , helpLabel
    , hitToast
    , hostTitle
    , hotSeatModeLabel
    , hullDamagedToast
    , hullLabel
    , hullStateText
    , joinRace
    , landPartyButton
    , landPartyHelp
    , landPartyHint
    , landTreasureStat
    , loadingBricks
    , mapPickerLabels
    , mapTitle
    , mapWeatherName
    , musicLabel
    , muteLabel
    , nauticalChartLabel
    , newPersonalBest
    , nextGoal
    , openPasted
    , partyCaughtToast
    , pasteFromClipboard
    , pastePlaceholder
    , pausePreviewLabel
    , peacefulSunkToast
    , personalBestShort
    , playPreviewLabel
    , playerOneLabel
    , playerTwoLabel
    , plotBuildHelp
    , plotBusyToast
    , pvpShootingLabel
    , pvpShootingOffLabel
    , qrCameraFailed
    , qrScanButton
    , qrScanNotABuild
    , qrScanNotARoom
    , qrScanNotAShip
    , qrScanOpened
    , qrScanPlayLink
    , qrScanRacerLink
    , qrScanRoomLink
    , qrShareCaption
    , qrTooLarge
    , qualityAutoLabel
    , qualityBalancedLabel
    , qualityHighLabel
    , qualityLowLabel
    , qualityModeLabel
    , qualityStatusLabel
    , readyMadeHulls
    , redCoatsName
    , reefScrapeToast
    , removeBuildLabel
    , restoreBuildLabel
    , resumedVoyageToast
    , returnToShipButton
    , roomCodeLabel
    , roomCodePlaceholder
    , roomQrButton
    , roomQrCaption
    , roomQrTitle
    , sailAgain
    , sailLevelName
    , sailStatusLabel
    , savedGameBadge
    , seasonName
    , seatReconnecting
    , setSail
    , shareCodeLabel
    , shareCopied
    , shareDialogTitle
    , shareDownloadIo
    , shareTab
    , shipLoadError
    , shipsSunkStat
    , shipwrecked
    , shipwreckedText
    , shipyardContinueHelp
    , shipyardControlsHelp
    , shipyardHelpTitle
    , shipyardMapHelp
    , shipyardMultiplayerHelp
    , shipyardPrivacyHelp
    , shipyardShipsHelp
    , slotLabel
    , slotOpen
    , soloModeLabel
    , speedLabel
    , standardDroppedToast
    , standardRepatriatedToast
    , standardSeizedToast
    , starsAria
    , startRace
    , steerLabel
    , tapAnchorToMoorLabel
    , tiltSailHelp
    , tiltToSteerLabel
    , title
    , toCode
    , tradeButton
    , tradeBuyLabel
    , tradeCargoLabel
    , tradeOkButton
    , tradeSellLabel
    , tradeTitle
    , treasureStat
    , treasureToast
    , turnLabel
    , unsinkableHullLabel
    , walkButton
    , walkKeysHelp
    , weatherName
    , weighAnchor
    , windDirection
    , you
    )

{-| Finnish and English copy of every piece of the Brick Sails interface.

Finnish is the default, like in the other Brick Frame games: the language
comes from the `language` flag the shared boot code reads from a `?lang=`
link or a saved choice (`runtime/language.js`), and only a code starting with
"en" picks English. The `Language` type is the shared one of `brick-frame-ui`.

Use the shared `I18n.Language` type (`Fi` / `En`) with it.

Boat names, the course and the weather keep their English names inside the
game (they are keys of saved data and of the multiplayer messages); only what
the player reads is translated here.

-}

import Game.MapParams exposing (Biome(..), MapParams, Season(..), WeatherKind(..))
import Game.MapPicker as MapPicker
import Game.MultiplayerUI exposing (ConnectionLabels)
import I18n exposing (Language(..))
import Sails.Coins as Coins
import Sails.Difficulty exposing (Difficulty(..))
import Sails.Trading exposing (Good(..))
import Sails.Types exposing (Faction(..))


{-| Alias for Language.
-}
type alias Lang =
    Language



-- LANGUAGE


{-| Language of a `language` flag: English for a code starting with "en",
Finnish for anything else (Finnish is the default).
-}
fromFlag : String -> Language
fromFlag code =
    if String.startsWith "en" (String.toLower (String.trim code)) then
        En

    else
        Fi


{-| Code saved for a language ("fi" or "en").
-}
toCode : Language -> String
toCode lang =
    case lang of
        Fi ->
            "fi"

        En ->
            "en"


pick : Language -> String -> String -> String
pick lang fi en =
    case lang of
        Fi ->
            fi

        En ->
            en



-- SHIPYARD


title : Language -> String
title lang =
    -- The game name is the same in both languages, so it is not a translated phrase.
    pick lang "Maata näkyvissä!" "Maata näkyvissä!"


{-| Name of a map biome (the same words as Brick Racer's, as a map code
means the same map in both games).
-}
biomeName : Language -> Biome -> String
biomeName lang biome =
    case biome of
        Farmland ->
            pick lang "Maaseutu" "Farmland"

        Boreal ->
            pick lang "Havumetsä" "Boreal"

        Fell ->
            pick lang "Tunturi" "Fell"

        Desert ->
            pick lang "Aavikko" "Desert"


{-| Name of a map season.
-}
seasonName : Language -> Season -> String
seasonName lang season =
    case season of
        Spring ->
            pick lang "Kevät" "Spring"

        Summer ->
            pick lang "Kesä" "Summer"

        Autumn ->
            pick lang "Syksy" "Autumn"

        Winter ->
            pick lang "Talvi" "Winter"


{-| Name of a map's weather.
-}
mapWeatherName : Language -> WeatherKind -> String
mapWeatherName lang weather =
    case weather of
        Clear ->
            pick lang "Selkeä" "Clear"

        Overcast ->
            pick lang "Pilvinen" "Overcast"

        Rain ->
            pick lang "Sade" "Rain"

        Storm ->
            pick lang "Ukkonen" "Storm"

        Fog ->
            pick lang "Sumu" "Fog"

        Snow ->
            pick lang "Lumi" "Snow"


{-| The course title of a map, such as "Boreal · Winter · Snow #48213".
-}
mapTitle : Language -> MapParams -> String
mapTitle lang map =
    String.join " · " [ biomeName lang map.biome, seasonName lang map.season, mapWeatherName lang map.weather ]
        ++ " #"
        ++ String.fromInt map.seed


{-| The words of the shared map picker.
-}
mapPickerLabels : Language -> MapPicker.Labels
mapPickerLabels lang =
    { biome = pick lang "Maasto" "Biome"
    , season = pick lang "Vuodenaika" "Season"
    , weather = pick lang "Sää" "Weather"
    , seed = pick lang "Siemen" "Seed"
    , random = pick lang "Arvo" "Random"
    , previous = pick lang "Edellinen kartta" "Previous map"
    , any = pick lang "Mikä vain" "Any"
    , code = pick lang "Karttakoodi (sama Pienajoissa)" "Map code (same in Brick Racer)"
    , biomeName = biomeName lang
    , seasonName = seasonName lang
    , weatherName = mapWeatherName lang
    }


{-| The shipyard's fourth world button: how many other ships sail the
sea, and whether they are hostile (`Sails.Difficulty`).
-}
difficultyLabel : Language -> String
difficultyLabel lang =
    pick lang "Muut laivat" "Other ships"


{-| Shown name of a sea setting (`Sails.Difficulty`).
-}
difficultyName : Language -> Difficulty -> String
difficultyName lang difficulty =
    case difficulty of
        NoNpcs ->
            pick lang "Ei muita laivoja" "No other ships"

        FriendlyNpcs ->
            pick lang "Muutama rauhallinen laiva" "A few peaceful ships"

        FewHostile ->
            pick lang "Muutama vihollislaiva" "A few hostile ships"

        Hostile ->
            pick lang "Paljon vihollislaivoja" "Many hostile ships"


{-| Shown name of a boat. Built-in boats keep their English `name` as their
key; a loaded build is "Your ship".
-}
boatName : Language -> String -> String
boatName lang name =
    case lang of
        En ->
            name

        Fi ->
            case name of
                "Sloop" ->
                    "Slooppi"

                "Schooner" ->
                    "Kuunari"

                "Catamaran" ->
                    -- A soft hyphen lets the narrow boat button break it.
                    "Kata\u{00AD}maraani"

                "Your ship" ->
                    "Oma laiva"

                _ ->
                    name


loadingBricks : Language -> Int -> Int -> String
loadingBricks lang loaded total =
    pick lang "Ladataan palikoita " "Loading bricks "
        ++ String.fromInt loaded
        ++ " / "
        ++ String.fromInt total


muteLabel : Language -> Bool -> String
muteLabel lang muted =
    if muted then
        pick lang "Äänet päälle" "Unmute"

    else
        pick lang "Mykistä" "Mute"


{-| The music button's label, in the same action wording as `muteLabel`:
"Music off" while the music plays, "Music on" once it is muted.
-}
musicLabel : Language -> Bool -> String
musicLabel lang muted =
    if muted then
        pick lang "Musiikki päälle" "Music on"

    else
        pick lang "Musiikki pois" "Music off"


stars : Int -> String
stars n =
    String.repeat n "★" ++ String.repeat (3 - n) "☆"


{-| A number of gold coins, such as "25 kolikkoa" or "25 coins".
-}
coinCount : Language -> Int -> String
coinCount lang n =
    String.fromInt n
        ++ (if n == 1 then
                pick lang " kolikko" " coin"

            else
                pick lang " kolikkoa" " coins"
           )


{-| Coins just won, after a toast: "+10 kolikkoa" or "+10 coins".
-}
coinsGained : Language -> Int -> String
coinsGained lang n =
    "+" ++ coinCount lang n


{-| Name of the coin count of the status panel (its tooltip).
-}
coinsLabel : Language -> String
coinsLabel lang =
    pick lang "Kultakolikot" "Gold coins"


{-| Label of the score, the coins won, on the finish screen.
-}
coinsScoreLabel : Language -> String
coinsScoreLabel lang =
    pick lang "Kultaa saaliina" "Gold won"


speedLabel : Language -> String
speedLabel lang =
    pick lang "Nopeus" "Speed"


turnLabel : Language -> String
turnLabel lang =
    pick lang "Käännös" "Turn"


setSail : Language -> String
setSail lang =
    pick lang "Seikkaile" "Set sail"


{-| Tooltip of a host button.
-}
hostTitle : Language -> Int -> String
hostTitle lang players =
    pick lang
        ("Avaa " ++ String.fromInt players ++ " pelaajan huone tälle näytölle")
        ("Host a " ++ String.fromInt players ++ "-player room on this screen")


roomCodePlaceholder : Language -> String
roomCodePlaceholder lang =
    pick lang "Huoneen koodi tai linkki" "Room code or link"


roomCodeLabel : Language -> String
roomCodeLabel lang =
    pick lang "Huoneen koodi" "Room code"


joinRace : Language -> String
joinRace lang =
    pick lang "Liity miehistöön" "Join the crew"


{-| A loaded build that could not be used, in the player's language. The
reasons come from `Sails.Ingest` in English.
-}
shipLoadError : Language -> String -> String
shipLoadError lang err =
    case lang of
        En ->
            err

        Fi ->
            case err of
                "Paste a build link first." ->
                    "Liitä ensin rakennelinkki."

                "That build link is damaged and could not be read." ->
                    "Rakennelinkki on vioittunut, eikä sitä voitu lukea."

                "That is not a build link. Copy the link from the building app." ->
                    "Tämä ei ole rakennelinkki. Kopioi linkki rakennussovelluksesta."

                "That build has no bricks." ->
                    "Rakennelmassa ei ole palikoita."

                _ ->
                    if String.startsWith "That build is too big" err then
                        case List.filterMap String.toInt (String.words (String.map digitsOnly err)) of
                            [ count, most ] ->
                                "Rakennelma on liian suuri purjehdittavaksi ("
                                    ++ String.fromInt count
                                    ++ " osaa, enintään "
                                    ++ String.fromInt most
                                    ++ ")."

                            _ ->
                                "Rakennelma on liian suuri purjehdittavaksi."

                    else if String.startsWith "Could not open that file: " err then
                        "Tiedostoa ei voitu avata: " ++ String.dropLeft (String.length "Could not open that file: ") err

                    else if String.startsWith "Not a boat: " err then
                        "Ei vene: " ++ unseaworthyReason (String.dropLeft (String.length "Not a boat: ") err)

                    else
                        err


digitsOnly : Char -> Char
digitsOnly c =
    if Char.isDigit c then
        c

    else
        ' '


unseaworthyReason : String -> String
unseaworthyReason reason =
    case reason of
        "Ship has insufficient hull volume to float upright." ->
            "rungossa ei ole tarpeeksi tilavuutta, jotta laiva kelluisi pystyssä."

        _ ->
            reason



-- HUD


windDirection : Language -> String
windDirection lang =
    pick lang "Tuulen suunta" "Wind direction"


{-| Shown name of the weather (`Sails.Weather.label` gives the English one).
-}
weatherName : Language -> String -> String
weatherName lang name =
    case lang of
        En ->
            name

        Fi ->
            case name of
                "Squall" ->
                    "Puuska"

                "Thunderstorm" ->
                    "Ukkosmyrsky"

                "Calm before the storm" ->
                    "Tyyntä ennen myrskyä"

                "Clearing" ->
                    "Selkenee"

                _ ->
                    name


{-| Toast when a voyage is resumed after a browser crash
(`Main`, from the saved voyage snapshot).
-}
resumedVoyageToast : Language -> String
resumedVoyageToast lang =
    pick lang "Jatketaan purjehdusta siitä, mihin jäätiin" "Resuming your voyage where it stopped"


backToBoats : Language -> String
backToBoats lang =
    pick lang "Takaisin veneisiin" "Back to boats"


steerLabel : Language -> Bool -> String
steerLabel lang left =
    if left then
        pick lang "Ohjaa vasemmalle" "Steer left"

    else
        pick lang "Ohjaa oikealle" "Steer right"


fireTitle : Language -> String
fireTitle lang =
    pick lang "Ammu tykeillä" "Fire cannons"


{-| Text of the FIRE button: fire when loaded, reloading otherwise.
-}
fireButton : Language -> Bool -> String
fireButton lang ready =
    if ready then
        pick lang "AMMU" "FIRE"

    else
        pick lang "LATAA" "LOAD"


goBanner : Language -> String
goBanner lang =
    pick lang "ANKKURIT YLÖS!" "ANCHORS AWEIGH!"


{-| Shown name of a sail setting (`Sails.Physics.sailLevels` names them in
English).
-}
sailLevelName : Language -> String -> String
sailLevelName lang name =
    case lang of
        En ->
            name

        Fi ->
            case name of
                "Down" ->
                    "Alas"

                "Storm" ->
                    "Myrsky"

                "Reefed" ->
                    "Reivi"

                "Full" ->
                    "Täysi"

                "Press" ->
                    "Kiri"

                _ ->
                    name


{-| Label of the sail badge in the top-left corner of the HUD.
-}
sailStatusLabel : Language -> String
sailStatusLabel lang =
    pick lang "Purjeet" "Sails"


hullLabel : Language -> String
hullLabel lang =
    pick lang "Runko" "Hull"


{-| The hull meter's state in words, by its `data-health-state` name (see
`Sails.Hull.healthStateName`): "ok", "yellow", "hurt" or "red".
-}
hullStateText : Language -> String -> String
hullStateText lang state =
    case state of
        "red" ->
            pick lang "Vaara: uppoamassa" "Danger: nearly sunk"

        "hurt" ->
            pick lang "Pahasti vaurioitunut" "Badly damaged"

        "yellow" ->
            pick lang "Varoitus: runko heikkenee" "Caution: hull weakening"

        _ ->
            pick lang "Kunnossa" "OK"


{-| Drop anchor button label and tooltip.
-}
dropAnchor : Language -> String
dropAnchor lang =
    pick lang "Laske ankkuri" "Drop anchor"


{-| Weigh anchor button label and tooltip.
-}
weighAnchor : Language -> String
weighAnchor lang =
    pick lang "Nosta ankkuri" "Weigh anchor"


{-| The button that sends the land party ashore from the anchored ship.
-}
landPartyButton : Language -> String
landPartyButton lang =
    pick lang "Maihinnousu" "Land party"


{-| The "Land party" button's tooltip: what going ashore is for.
-}
landPartyHint : Language -> String
landPartyHint lang =
    pick lang
        "Lähetä miehistö maihin etsimään saaren aarteen X-merkki"
        "Send the crew ashore to dig up the island's treasure X"


{-| The help modal's line on the land party's buttons and keys: "Land party"
at anchor beside an island, "Return to ship" ashore.
-}
landPartyHelp : Language -> String
landPartyHelp lang =
    pick lang
        ("Ankkurissa saaren vieressä: L tai ”" ++ landPartyButton lang ++ "” vie miehistön maihin, ja L tai ”" ++ returnToShipButton lang ++ "” palauttaa sen laivaan")
        ("At anchor beside an island: press L or " ++ landPartyButton lang ++ " to send the crew ashore, or L / " ++ returnToShipButton lang ++ " to return")


{-| The button that calls the land party back on board.
-}
returnToShipButton : Language -> String
returnToShipButton lang =
    pick lang "Takaisin laivaan" "Return to ship"


{-| The land party's walk button, held to walk forward.
-}
walkButton : Language -> String
walkButton lang =
    pick lang "Kävele" "Walk"


{-| The help modal's line on walking the land party ashore.
-}
walkKeysHelp : Language -> String
walkKeysHelp lang =
    pick lang
        "Maissa: W / S tai ↑ / ↓ kävele, A / D tai ← / → käänny"
        "Ashore: W / S or Up / Down to walk, A / D or Left / Right to turn"


{-| Toast when the anchor is dropped.
-}
anchorDroppedToast : Language -> String
anchorDroppedToast lang =
    pick lang "Ankkuri laskettu!" "Anchor dropped!"


{-| Toast when the anchor is weighed.
-}
anchorWeighedToast : Language -> String
anchorWeighedToast lang =
    pick lang "Ankkuri nostettu!" "Anchor weighed!"


{-| Toast while the browser restores the lost 3D graphics (WebGL context);
the voyage waits meanwhile.
-}
graphicsRestoring : Language -> String
graphicsRestoring lang =
    pick lang "Grafiikkaa palautetaan…" "Restoring graphics…"


{-| Toast when the lost 3D graphics (WebGL context) could not be restored
after several tries; the player can leave the voyage.
-}
graphicsFailed : Language -> String
graphicsFailed lang =
    pick lang "Grafiikkaa ei voitu palauttaa" "Graphics could not be restored"


shipwrecked : Language -> String
shipwrecked lang =
    pick lang "Haaksirikko!" "Shipwrecked!"


shipwreckedText : Language -> String
shipwreckedText lang =
    pick lang
        "Laivasi hajosi palikoiksi riutalla. Tämä seikkailu päättyi: väistä riuttoja ja ota isot aallot rauhallisesti."
        "Your ship broke apart on the reef. This voyage is lost: steer clear of the reefs and ease into big waves."


sailAgain : Language -> String
sailAgain lang =
    pick lang "Uudestaan" "Sail again"


{-| Label of the time sailed on the finish screen (shown, not ranked).
-}
finalTimeLabel : Language -> String
finalTimeLabel lang =
    pick lang "Aika" "Time"


{-| Finish screen stat: patrol ships sunk.
-}
shipsSunkStat : Language -> String
shipsSunkStat lang =
    pick lang "Upotetut" "Ships sunk"


{-| Finish screen stat: treasure found.
-}
treasureStat : Language -> String
treasureStat lang =
    pick lang "Aarteet" "Treasure"


{-| Finish screen stat: land treasure dug up by the land party (a bonus).
-}
landTreasureStat : Language -> String
landTreasureStat lang =
    pick lang "Maa-aarteet" "Land treasure"



-- TOASTS


{-| A treasure chest taken aboard, with its coins.
-}
treasureToast : Language -> Int -> String
treasureToast lang coins =
    pick lang "Aarre! " "Treasure! " ++ coinsGained lang coins


finishToast : Language -> String
finishToast lang =
    pick lang "SATAMASSA!" "LAND HO!"


{-| Shown name of a faction in the War of the Three Ensigns.
-}
factionName : Language -> Faction -> String
factionName lang faction =
    case faction of
        Pirates ->
            piratesName lang

        BlueCoats ->
            blueCoatsName lang

        RedCoats ->
            redCoatsName lang


{-| Pirate faction name.
-}
piratesName : Language -> String
piratesName lang =
    pick lang "Merirosvot" "Pirates"


{-| BlueCoats faction name.
-}
blueCoatsName : Language -> String
blueCoatsName lang =
    pick lang "Sinitakit" "BlueCoats"


{-| RedCoats faction name.
-}
redCoatsName : Language -> String
redCoatsName lang =
    pick lang "Punatakit" "RedCoats"


{-| Shown name of each faction's stronghold citadel.
-}
citadelName : Language -> Faction -> String
citadelName lang faction =
    case faction of
        Pirates ->
            pick lang "Salakuljettajan poukama" "Smuggler's Reach"

        BlueCoats ->
            pick lang "Kuvernöörin ankkuripaikka" "Governor's Anchorage"

        RedCoats ->
            pick lang "Port Royal Palikka" "Port Royal Brick"


{-| A faction ship came alongside and boarded the boat.
-}
factionBoardingToast : Faction -> Lang -> String
factionBoardingToast faction lang =
    case faction of
        Pirates ->
            pick lang "Merirosvot kimppuun!" "Pirates boarded!"

        BlueCoats ->
            pick lang "Sinitakit kimppuun!" "BlueCoats boarded!"

        RedCoats ->
            pick lang "Punatakit kimppuun!" "RedCoats boarded!"


{-| A faction ship put a band of pirates ashore after the land party.
-}
bandLandedToast : Faction -> Lang -> String
bandLandedToast faction lang =
    case faction of
        Pirates ->
            pick lang "Merirosvot rantautuvat! Juokse!" "Pirates landing! Run!"

        BlueCoats ->
            pick lang "Sinitakit rantautuvat! Juokse!" "BlueCoats landing! Run!"

        RedCoats ->
            pick lang "Punatakit rantautuvat! Juokse!" "RedCoats landing! Run!"


{-| The pirate band caught the land party and took it back to the ship,
with the coins it took (none shown when the purse was empty).
-}
partyCaughtToast : Lang -> Int -> String
partyCaughtToast lang coins =
    pick lang "Maihinnousuryhmä kiinni!" "Land party caught!"
        ++ (if coins > 0 then
                " -" ++ coinCount lang coins

            else
                ""
           )


{-| A cannon ball sank a faction patrol ship.
-}
factionSunkToast : Faction -> Lang -> String
factionSunkToast faction lang =
    case faction of
        Pirates ->
            pick lang "Merirosvo upposi!" "Pirate sunk!"

        BlueCoats ->
            pick lang "Sinitakki upposi!" "BlueCoat sunk!"

        RedCoats ->
            pick lang "Punatakki upposi!" "RedCoat sunk!"


{-| A player seized an enemy faction's regalia standard from their harbor.
-}
standardSeizedToast : Faction -> Lang -> String
standardSeizedToast faction lang =
    case faction of
        Pirates ->
            pick lang "Merirosvojen lippu vallattu! Suuntaa kotisatamaan!" "Seized the Pirate Standard! Head for home port!"

        BlueCoats ->
            pick lang "Kuvernöörin vaakuna vallattu! Suuntaa kotisatamaan!" "Seized the Governor's Golden Crest! Head for home port!"

        RedCoats ->
            pick lang "Kuninkaallinen sotalippu vallattu! Suuntaa kotisatamaan!" "Seized the Crown's Royal Ensign! Head for home port!"


{-| A carried standard fell into the sea upon ship destruction or wreck.
-}
standardDroppedToast : Faction -> Lang -> String
standardDroppedToast faction lang =
    case faction of
        Pirates ->
            pick lang "Merirosvojen lippu putosi aaltoihin!" "Pirate Standard lost at sea!"

        BlueCoats ->
            pick lang "Kuvernöörin vaakuna putosi aaltoihin!" "Governor's Crest lost at sea!"

        RedCoats ->
            pick lang "Kuninkaallinen sotalippu putosi aaltoihin!" "Royal Ensign lost at sea!"


{-| A seized standard was successfully returned and repatriated to home citadel.
-}
standardRepatriatedToast : Faction -> Lang -> String
standardRepatriatedToast faction lang =
    case faction of
        Pirates ->
            pick lang "Merirosvojen lippu kotiutettu!" "Pirate Standard repatriated!"

        BlueCoats ->
            pick lang "Kuvernöörin vaakuna kotiutettu!" "Governor's Crest repatriated!"

        RedCoats ->
            pick lang "Kuninkaallinen sotalippu kotiutettu!" "Royal Ensign repatriated!"


{-| A warning when a deep keel scrapes a shallow coral reef.
-}
reefScrapeToast : Lang -> String
reefScrapeToast lang =
    pick lang "Riutta raapii köliä!" "The reef scrapes your keel!"


{-| The spectral ghost ship emerges from the squall mist.
-}
ghostShipAppearedToast : Lang -> String
ghostShipAppearedToast lang =
    pick lang "Aavelaiva nousee sumusta!" "The Ghost Ship rises from the mist!"


{-| The ghost ship was hit by cannon fire and banished into the spirit realm.
-}
ghostShipBanishedToast : Lang -> String
ghostShipBanishedToast lang =
    pick lang "Aavelaiva karkotettu!" "Ghost Ship banished!"


{-| The player's cannons sank a peaceful ship: the coins it cost.
-}
peacefulSunkToast : Lang -> Int -> String
peacefulSunkToast lang n =
    pick lang "Rauhallinen laiva upposi. -" "Peaceful ship sunk. -"
        ++ coinCount lang n
        ++ "."


{-| A harbour's pier was smashed: no docking there now, sail on.
-}
harbourSmashedToast : Language -> String
harbourSmashedToast lang =
    pick lang "Laituri hajosi! Sinne ei voi enää kiinnittyä." "The pier is smashed! No docking there now."


harbourToast : Language -> Int -> Int -> String
harbourToast lang n total =
    pick lang "Satama " "Harbour " ++ String.fromInt n ++ "/" ++ String.fromInt total


{-| A cannon ball sank a ship.
-}
hitToast : Language -> String
hitToast lang =
    pick lang "Osuma!" "Hit!"


hullDamagedToast : Language -> Int -> String
hullDamagedToast lang pct =
    pick lang "Runko vaurioitui: " "Hull damaged: " ++ String.fromInt pct ++ "%"



-- RESULTS


{-| Headline of the finish screen by its stars.
-}
headline : Language -> Int -> String
headline lang starCount =
    case starCount of
        3 ->
            pick lang "Merirosvokuninkaan arvoista!" "Fit for a pirate king!"

        2 ->
            pick lang "Hienoa merimiestaitoa!" "Fine seamanship!"

        _ ->
            pick lang "Satamassa!" "Safe in harbour!"


starsAria : Language -> Int -> String
starsAria lang n =
    String.fromInt n ++ pick lang " tähteä" " stars"


{-| The coins for 3 stars, on the finish screen.
-}
nextGoal : Language -> Int -> String
nextGoal lang target =
    pick lang "3 tähteä: " "3 stars at " ++ coinCount lang target


newPersonalBest : Language -> String
newPersonalBest lang =
    pick lang "Uusi oma ennätys!" "New personal best!"


{-| The best coins so far, on the finish screen.
-}
personalBestShort : Language -> Int -> String
personalBestShort lang coins =
    pick lang "Paras: " "Best: " ++ coinCount lang coins



-- MULTIPLAYER


copyRoomLink : Language -> String
copyRoomLink lang =
    pick lang "Kopioi huoneen linkki" "Copy room link"


copyLink : Language -> String
copyLink lang =
    pick lang "Kopioi linkki" "Copy link"


startRace : Language -> String
startRace lang =
    pick lang "LÄHDE SEIKKAILUUN" "SET SAIL"


slotLabel : Language -> Int -> String
slotLabel lang slot =
    pick lang "Paikka " "Slot " ++ String.fromInt slot


slotOpen : Language -> Int -> String
slotOpen lang slot =
    slotLabel lang slot ++ pick lang " vapaa" " open"


{-| A player's own name tag, "(you)".
-}
you : Language -> String
you lang =
    pick lang "(sinä)" "(you)"


{-| The words of the room's connection banner
(`Game.MultiplayerUI.viewConnectionBanner`) and of the change-of-host
toasts (`Sails.Toast`).
-}
connectionLabels : Language -> ConnectionLabels
connectionLabels lang =
    { hostLost = connectionHostLost lang
    , reconnecting = connectionReconnecting lang
    , migrating = connectionMigrating lang
    , becameHost = becameHostNotice lang
    , hostChanged = hostChangedNotice lang
    , rejoinedAsPlayer = rejoinedAsPlayerNotice lang
    , continueSolo = continueSolo lang
    , leave = leaveRoom lang
    }


{-| The room's host dropped out; the banner counts down after it.
-}
connectionHostLost : Language -> String
connectionHostLost lang =
    pick lang "Isännän yhteys katkesi — odotetaan sen paluuta…" "Host disconnected — waiting for them to return…"


{-| This page's room lost its signalling and reconnects; the voyage goes on.
-}
connectionReconnecting : Language -> String
connectionReconnecting lang =
    pick lang "Yhdistetään huoneeseen uudelleen…" "Reconnecting to the room…"


{-| This page is taking the room over as its new host.
-}
connectionMigrating : Language -> String
connectionMigrating lang =
    pick lang "Otetaan huone hoitoon…" "Taking over the room…"


{-| This page took the room over: it hosts the room now.
-}
becameHostNotice : Language -> String -> String
becameHostNotice lang roomId =
    pick lang ("Olet nyt huoneen " ++ roomId ++ " isäntä") ("You are now hosting room " ++ roomId)


{-| Another player took the room over.
-}
hostChangedNotice : Language -> String -> String
hostChangedNotice lang name =
    name ++ pick lang " on nyt isäntä" " is now hosting"


{-| A reloaded host found its room taken over and sails on in the crew.
-}
rejoinedAsPlayerNotice : Language -> String -> String
rejoinedAsPlayerNotice lang name =
    name ++ pick lang " on nyt isäntä — palasit miehistöön." " is hosting now — you rejoined the crew."


{-| Leave the room whose host is lost but keep sailing alone.
-}
continueSolo : Language -> String
continueSolo lang =
    pick lang "Jatka yksin" "Continue solo"


{-| Leave the room whose host is lost, back to the boats.
-}
leaveRoom : Language -> String
leaveRoom lang =
    pick lang "Poistu huoneesta" "Leave room"


{-| The roster tag of a crewmate whose seat the room keeps while it reconnects.
-}
seatReconnecting : Language -> String
seatReconnecting lang =
    pick lang "yhdistää uudelleen…" "reconnecting…"


{-| Headline of a room's finish screen while crewmates are still at sea:
how many ships of the crew are in port.
-}
crewWaiting : Language -> Int -> Int -> String
crewWaiting lang inPort total =
    pick lang "Odotetaan miehistöä " "Waiting for the crew "
        ++ String.fromInt inPort
        ++ "/"
        ++ String.fromInt total


{-| Headline of a room's finish screen once the whole crew is in port, by
the crew's stars.
-}
crewHeadline : Language -> Int -> String
crewHeadline lang starCount =
    case starCount of
        3 ->
            pick lang "Merirosvokuninkaan miehistö!" "A pirate king's crew!"

        2 ->
            pick lang "Hienoa yhteispurjehdusta!" "Fine sailing together!"

        _ ->
            pick lang "Koko miehistö satamassa!" "The whole crew made port!"


{-| Under the crew's time: what it is, and how many ships are in port.
-}
crewTimeLabel : Language -> Int -> Int -> String
crewTimeLabel lang inPort total =
    pick lang "Miehistön aika · satamassa " "Crew time · in port "
        ++ String.fromInt inPort
        ++ "/"
        ++ String.fromInt total



-- FACTIONS & STRONGHOLDS
-- CHECKS


{-| Every phrase of the interface in both languages, by key, so a test can
check that none is missing (see `tests/LanguageTest.elm`).
-}
allPhrases : List ( String, Language -> String )
allPhrases =
    [ ( "biome Desert", \l -> biomeName l Desert )
    , ( "season Winter", \l -> seasonName l Winter )
    , ( "map weather Snow", \l -> mapWeatherName l Snow )
    , ( "difficultyLabel", difficultyLabel )
    , ( "difficulty NoNpcs", \l -> difficultyName l NoNpcs )
    , ( "difficulty FriendlyNpcs", \l -> difficultyName l FriendlyNpcs )
    , ( "difficulty FewHostile", \l -> difficultyName l FewHostile )
    , ( "difficulty Hostile", \l -> difficultyName l Hostile )
    , ( "boatName Sloop", \l -> boatName l "Sloop" )
    , ( "boatName Schooner", \l -> boatName l "Schooner" )
    , ( "boatName Catamaran", \l -> boatName l "Catamaran" )
    , ( "boatName Your ship", \l -> boatName l "Your ship" )
    , ( "configHeading", configHeading )
    , ( "fullscreenLabel", fullscreenLabel )
    , ( "exitFullscreenLabel", exitFullscreenLabel )
    , ( "fourthFramingOffLabel", fourthFramingOffLabel )
    , ( "plotBusyToast", plotBusyToast )
    , ( "pvpShootingLabel", pvpShootingLabel )
    , ( "pvpShootingOffLabel", pvpShootingOffLabel )
    , ( "dynamicSplitLabel", dynamicSplitLabel )
    , ( "alwaysSplitLabel", alwaysSplitLabel )
    , ( "unsinkableHullLabel", unsinkableHullLabel )
    , ( "freeBuildingLabel", freeBuildingLabel )
    , ( "loadingBricks", \l -> loadingBricks l 1 2 )
    , ( "muteLabel muted", \l -> muteLabel l True )
    , ( "muteLabel unmuted", \l -> muteLabel l False )
    , ( "musicLabel muted", \l -> musicLabel l True )
    , ( "musicLabel playing", \l -> musicLabel l False )
    , ( "coinsGained", \l -> coinsGained l 10 )
    , ( "coinsLabel", coinsLabel )
    , ( "coinsScoreLabel", coinsScoreLabel )
    , ( "speedLabel", speedLabel )
    , ( "turnLabel", turnLabel )
    , ( "setSail", setSail )
    , ( "hostTitle", \l -> hostTitle l 2 )
    , ( "roomCodePlaceholder", roomCodePlaceholder )
    , ( "roomCodeLabel", roomCodeLabel )
    , ( "joinRace", joinRace )
    , ( "shipLoadError empty", \l -> shipLoadError l "Paste a build link first." )
    , ( "shipLoadError damaged", \l -> shipLoadError l "That build link is damaged and could not be read." )
    , ( "shipLoadError not a link", \l -> shipLoadError l "That is not a build link. Copy the link from the building app." )
    , ( "shipLoadError no bricks", \l -> shipLoadError l "That build has no bricks." )
    , ( "shipLoadError too big", \l -> shipLoadError l "That build is too big to sail here (900 parts, at most 400)." )
    , ( "shipLoadError not a boat", \l -> shipLoadError l "Not a boat: Ship has insufficient hull volume to float upright." )
    , ( "shipLoadError file", \l -> shipLoadError l "Could not open that file: x" )
    , ( "harbourSmashedToast", harbourSmashedToast )
    , ( "windDirection", windDirection )
    , ( "weather Squall", \l -> weatherName l "Squall" )
    , ( "weather Thunderstorm", \l -> weatherName l "Thunderstorm" )
    , ( "weather Calm", \l -> weatherName l "Calm before the storm" )
    , ( "weather Clearing", \l -> weatherName l "Clearing" )
    , ( "resumedVoyageToast", resumedVoyageToast )
    , ( "backToBoats", backToBoats )
    , ( "steerLabel left", \l -> steerLabel l True )
    , ( "steerLabel right", \l -> steerLabel l False )
    , ( "fireTitle", fireTitle )
    , ( "fireButton ready", \l -> fireButton l True )
    , ( "fireButton loading", \l -> fireButton l False )
    , ( "goBanner", goBanner )
    , ( "sailLevel Down", \l -> sailLevelName l "Down" )
    , ( "sailLevel Storm", \l -> sailLevelName l "Storm" )
    , ( "sailLevel Reefed", \l -> sailLevelName l "Reefed" )
    , ( "sailLevel Full", \l -> sailLevelName l "Full" )
    , ( "sailLevel Press", \l -> sailLevelName l "Press" )
    , ( "sailStatusLabel", sailStatusLabel )
    , ( "hullLabel", hullLabel )
    , ( "hullState ok", \l -> hullStateText l "ok" )
    , ( "hullState yellow", \l -> hullStateText l "yellow" )
    , ( "hullState hurt", \l -> hullStateText l "hurt" )
    , ( "hullState red", \l -> hullStateText l "red" )
    , ( "dropAnchor", dropAnchor )
    , ( "weighAnchor", weighAnchor )
    , ( "anchorDroppedToast", anchorDroppedToast )
    , ( "anchorWeighedToast", anchorWeighedToast )
    , ( "landPartyButton", landPartyButton )
    , ( "landPartyHint", landPartyHint )
    , ( "landPartyHelp", landPartyHelp )
    , ( "returnToShipButton", returnToShipButton )
    , ( "walkButton", walkButton )
    , ( "walkKeysHelp", walkKeysHelp )
    , ( "graphicsRestoring", graphicsRestoring )
    , ( "graphicsFailed", graphicsFailed )
    , ( "shipwrecked", shipwrecked )
    , ( "shipwreckedText", shipwreckedText )
    , ( "sailAgain", sailAgain )
    , ( "factionBoardingToast Pirates", factionBoardingToast Pirates )
    , ( "factionBoardingToast BlueCoats", factionBoardingToast BlueCoats )
    , ( "factionBoardingToast RedCoats", factionBoardingToast RedCoats )
    , ( "bandLandedToast Pirates", bandLandedToast Pirates )
    , ( "bandLandedToast BlueCoats", bandLandedToast BlueCoats )
    , ( "bandLandedToast RedCoats", bandLandedToast RedCoats )
    , ( "partyCaughtToast", \l -> partyCaughtToast l 15 )
    , ( "factionSunkToast Pirates", factionSunkToast Pirates )
    , ( "factionSunkToast BlueCoats", factionSunkToast BlueCoats )
    , ( "factionSunkToast RedCoats", factionSunkToast RedCoats )
    , ( "faction Pirates", \l -> factionName l Pirates )
    , ( "faction BlueCoats", \l -> factionName l BlueCoats )
    , ( "faction RedCoats", \l -> factionName l RedCoats )
    , ( "citadel Pirates", \l -> citadelName l Pirates )
    , ( "citadel BlueCoats", \l -> citadelName l BlueCoats )
    , ( "citadel RedCoats", \l -> citadelName l RedCoats )
    , ( "standardSeizedToast Pirates", standardSeizedToast Pirates )
    , ( "standardSeizedToast BlueCoats", standardSeizedToast BlueCoats )
    , ( "standardSeizedToast RedCoats", standardSeizedToast RedCoats )
    , ( "standardDroppedToast Pirates", standardDroppedToast Pirates )
    , ( "standardDroppedToast BlueCoats", standardDroppedToast BlueCoats )
    , ( "standardDroppedToast RedCoats", standardDroppedToast RedCoats )
    , ( "standardRepatriatedToast Pirates", standardRepatriatedToast Pirates )
    , ( "standardRepatriatedToast BlueCoats", standardRepatriatedToast BlueCoats )
    , ( "standardRepatriatedToast RedCoats", standardRepatriatedToast RedCoats )
    , ( "reefScrapeToast", reefScrapeToast )
    , ( "ghostShipAppearedToast", ghostShipAppearedToast )
    , ( "ghostShipBanishedToast", ghostShipBanishedToast )
    , ( "peacefulSunkToast", \l -> peacefulSunkToast l Coins.peacefulSunk )
    , ( "finalTimeLabel", finalTimeLabel )
    , ( "shipsSunkStat", shipsSunkStat )
    , ( "treasureStat", treasureStat )
    , ( "landTreasureStat", landTreasureStat )
    , ( "treasureToast", \l -> treasureToast l 25 )
    , ( "finishToast", finishToast )
    , ( "harbourToast", \l -> harbourToast l 1 7 )
    , ( "hitToast", hitToast )
    , ( "hullDamagedToast", \l -> hullDamagedToast l 80 )
    , ( "headline 3", \l -> headline l 3 )
    , ( "headline 2", \l -> headline l 2 )
    , ( "headline 1", \l -> headline l 1 )
    , ( "starsAria", \l -> starsAria l 2 )
    , ( "nextGoal", \l -> nextGoal l 75 )
    , ( "newPersonalBest", newPersonalBest )
    , ( "personalBestShort", \l -> personalBestShort l 60 )
    , ( "copyRoomLink", copyRoomLink )
    , ( "copyLink", copyLink )
    , ( "startRace", startRace )
    , ( "slotLabel", \l -> slotLabel l 2 )
    , ( "slotOpen", \l -> slotOpen l 2 )
    , ( "you", you )
    , ( "connectionHostLost", connectionHostLost )
    , ( "connectionReconnecting", connectionReconnecting )
    , ( "connectionMigrating", connectionMigrating )
    , ( "becameHostNotice", \l -> becameHostNotice l "CREW42" )
    , ( "hostChangedNotice", \l -> hostChangedNotice l "Sailor 2" )
    , ( "rejoinedAsPlayerNotice", \l -> rejoinedAsPlayerNotice l "Sailor 2" )
    , ( "continueSolo", continueSolo )
    , ( "leaveRoom", leaveRoom )
    , ( "seatReconnecting", seatReconnecting )
    , ( "crewWaiting", \l -> crewWaiting l 1 2 )
    , ( "crewHeadline 3", \l -> crewHeadline l 3 )
    , ( "crewHeadline 2", \l -> crewHeadline l 2 )
    , ( "crewHeadline 1", \l -> crewHeadline l 1 )
    , ( "crewTimeLabel", \l -> crewTimeLabel l 2 2 )
    , ( "editShipButton", editShipButton )
    , ( "buildOwnShip", buildOwnShip )
    , ( "buildHistoryHeading", buildHistoryHeading )
    , ( "buildHistoryEmpty", buildHistoryEmpty )
    , ( "buildHistoryCurrent", buildHistoryCurrent )
    , ( "buildHistoryRestored", buildHistoryRestored )
    , ( "buildHistoryParts", \l -> buildHistoryParts l 12 )
    , ( "buildHistoryAge now", \l -> buildHistoryAge l 10 )
    , ( "buildHistoryAge minutes", \l -> buildHistoryAge l (5 * 60 * 1000) )
    , ( "buildHistoryAge hours", \l -> buildHistoryAge l (3 * 60 * 60 * 1000) )
    , ( "buildHistoryAge days", \l -> buildHistoryAge l (2 * 24 * 60 * 60 * 1000) )
    , ( "restoreBuildLabel", \l -> restoreBuildLabel l "Sloop Hull" )
    , ( "removeBuildLabel", \l -> removeBuildLabel l "Sloop Hull" )
    , ( "crewHeading", crewHeading )
    , ( "crewVisualLabel", crewVisualLabel )
    , ( "byChance", byChance )
    , ( "editSeed", editSeed )
    , ( "groupLockedLabel", groupLockedLabel )
    , ( "groupOpenLabel", groupOpenLabel )
    , ( "groupDisabledLabel", groupDisabledLabel )
    , ( "qrShareCaption", qrShareCaption )
    , ( "qrTooLarge", \l -> qrTooLarge l 1500 1273 )
    , ( "qrScanButton", qrScanButton )
    , ( "qrScanOpened", qrScanOpened )
    , ( "qrScanRacerLink", qrScanRacerLink )
    , ( "qrScanPlayLink", qrScanPlayLink )
    , ( "qrScanRoomLink", qrScanRoomLink )
    , ( "qrScanNotARoom", qrScanNotARoom )
    , ( "qrScanNotABuild", qrScanNotABuild )
    , ( "qrScanNotAShip", qrScanNotAShip )
    , ( "qrCameraFailed", qrCameraFailed )
    , ( "readyMadeHulls", readyMadeHulls )
    , ( "pastePlaceholder", pastePlaceholder )
    , ( "openPasted", openPasted )
    , ( "pasteFromClipboard", pasteFromClipboard )
    , ( "clipboardDenied", clipboardDenied )
    , ( "clipboardUnavailable", clipboardUnavailable )
    , ( "clipboardEmpty", clipboardEmpty )
    , ( "shareTab", shareTab )
    , ( "shareDialogTitle", shareDialogTitle )
    , ( "shareCodeLabel", shareCodeLabel )
    , ( "copyShareLink", copyShareLink )
    , ( "copyButton", copyButton )
    , ( "shareCopied", shareCopied )
    , ( "shareDownloadIo", shareDownloadIo )
    , ( "closeDialog", closeDialog )
    , ( "tradeButton", tradeButton )
    , ( "tradeTitle", tradeTitle )
    , ( "tradeBuyLabel", tradeBuyLabel )
    , ( "tradeSellLabel", tradeSellLabel )
    , ( "tradeCargoLabel", tradeCargoLabel )
    , ( "goodName Timber", \l -> goodName l Timber )
    , ( "goodName Spice", \l -> goodName l Spice )
    , ( "goodName Fish", \l -> goodName l Fish )
    , ( "goodName Stone", \l -> goodName l Stone )
    , ( "buildPlotButton new", \l -> buildPlotButton l False )
    , ( "buildPlotButton edit", \l -> buildPlotButton l True )
    , ( "brickCostHint", brickCostHint )
    , ( "roomQrButton", roomQrButton )
    , ( "roomQrTitle", roomQrTitle )
    , ( "roomQrCaption", roomQrCaption )
    , ( "controlsTitle", controlsTitle )
    , ( "cannonKeyBadge", cannonKeyBadge )
    , ( "tiltToSteerLabel", tiltToSteerLabel )
    , ( "tapAnchorToMoorLabel", tapAnchorToMoorLabel )
    , ( "pausePreviewLabel", pausePreviewLabel )
    , ( "playPreviewLabel", playPreviewLabel )
    , ( "bricksReadyLabel", bricksReadyLabel )
    , ( "helpLabel", helpLabel )
    , ( "extraKeysHelp", extraKeysHelp )
    , ( "gamepadHelp", gamepadHelp )
    , ( "harbourTradeHelp", harbourTradeHelp )
    , ( "plotBuildHelp", plotBuildHelp )
    , ( "tiltSailHelp", tiltSailHelp )
    , ( "shipyardHelpTitle", shipyardHelpTitle )
    , ( "shipyardShipsHelp", shipyardShipsHelp )
    , ( "shipyardMapHelp", shipyardMapHelp )
    , ( "shipyardMultiplayerHelp", shipyardMultiplayerHelp )
    , ( "shipyardContinueHelp", shipyardContinueHelp )
    , ( "buildHelpTitle", buildHelpTitle )
    , ( "buildShipModeHelp", buildShipModeHelp )
    , ( "buildPlotModeHelp", buildPlotModeHelp )
    , ( "buildControlsHelp", buildControlsHelp )
    , ( "buildGamepadHelp", buildGamepadHelp )
    , ( "soloModeLabel", soloModeLabel )
    , ( "hotSeatModeLabel", hotSeatModeLabel )
    , ( "playerOneLabel", playerOneLabel )
    , ( "playerTwoLabel", playerTwoLabel )
    , ( "fourthFramingLabel", fourthFramingLabel )
    ]


{-| Button that opens "Your ship" in the ship editor again.
-}
editShipButton : Language -> String
editShipButton lang =
    pick lang "Muokkaa laivaa" "Edit ship"


{-| The shipyard's builder button, when there is no ship of your own to edit.
-}
buildOwnShip : Language -> String
buildOwnShip lang =
    pick lang "Rakenna oma laiva" "Build your own ship"



-- BUILD HISTORY (the ship editor's hulls drawer)


{-| Heading of the saved builds in the hulls drawer.
-}
buildHistoryHeading : Language -> String
buildHistoryHeading lang =
    pick lang "Aiemmat rakennelmat" "Previous builds"


{-| Shown in place of the saved builds before there are any.
-}
buildHistoryEmpty : Language -> String
buildHistoryEmpty lang =
    pick lang "Rakennelmasi tallentuvat tähän, kun rakennat." "Your builds are saved here as you build."


{-| Badge of the saved build that is open in the editor.
-}
buildHistoryCurrent : Language -> String
buildHistoryCurrent lang =
    pick lang "Työn alla" "In progress"


{-| Notice after a saved build was opened again.
-}
buildHistoryRestored : Language -> String
buildHistoryRestored lang =
    pick lang "↺ Aiempi rakennelma palautettu" "↺ Earlier build restored"


{-| The part count of a saved build.
-}
buildHistoryParts : Language -> Int -> String
buildHistoryParts lang n =
    String.fromInt n ++ pick lang " osaa" " parts"


{-| How long ago a build was saved, from its age in milliseconds.
-}
buildHistoryAge : Language -> Int -> String
buildHistoryAge lang ms =
    let
        minutes =
            ms // 60000

        hours =
            minutes // 60

        days =
            hours // 24
    in
    if minutes < 1 then
        pick lang "juuri nyt" "just now"

    else if hours < 1 then
        String.fromInt minutes ++ pick lang " min sitten" " min ago"

    else if days < 1 then
        String.fromInt hours ++ pick lang " t sitten" " h ago"

    else
        String.fromInt days ++ pick lang " pv sitten" " d ago"


{-| Label of a saved build's card, which opens it again.
-}
restoreBuildLabel : Language -> String -> String
restoreBuildLabel lang name =
    pick lang ("Palauta rakennelma: " ++ name) ("Restore build: " ++ name)


{-| Label of a saved build's remove button.
-}
removeBuildLabel : Language -> String -> String
removeBuildLabel lang name =
    pick lang ("Poista tallennettu rakennelma: " ++ name) ("Remove saved build: " ++ name)


{-| Heading of the shipyard's online play cards.
-}
crewHeading : Language -> String
crewHeading lang =
    pick lang "Purjehdi yhdessä" "Sail together"


{-| Said of a world setting that is left to chance (decided by the seed).
-}
byChance : Language -> String
byChance lang =
    pick lang "sattuman mukaan" "by chance"


{-| Tooltip of the seed number, which opens the seed field.
-}
editSeed : Language -> String
editSeed lang =
    pick lang "Muuta siementä tai liitä karttakoodi" "Change the seed or paste a map code"



-- GROUPING LOCK AND HULL LOCK (the ship editor's palette row)


{-| Grouping lock button when the selection is exactly one group.
-}
groupLockedLabel : Language -> String
groupLockedLabel lang =
    pick lang "Ryhmä lukittu (paina vapauttaaksesi palikat)" "Group locked (press to release the bricks)"


{-| Grouping lock button when the selection can be merged into one group.
-}
groupOpenLabel : Language -> String
groupOpenLabel lang =
    pick lang "Ryhmä auki (paina lukitaksesi valitut palikat yhdeksi ryhmäksi)" "Group open (press to lock the selected bricks into one group)"


{-| Grouping lock button when nothing is selected.
-}
groupDisabledLabel : Language -> String
groupDisabledLabel lang =
    pick lang "Valitse palikoita ryhmitelläksesi ne" "Select bricks to group them"



-- BUILD BY QR CODE (the ship editor's share dialog and hulls drawer)


{-| Caption under the build's QR code.
-}
qrShareCaption : Language -> String
qrShareCaption lang =
    pick lang "Skannaa puhelimella ja jatka rakentamista siellä." "Scan with your phone to keep building there."


{-| Shown instead of a QR code when the build link is too long for one: its
length and the longest link a code is drawn for.
-}
qrTooLarge : Language -> Int -> Int -> String
qrTooLarge lang length limit =
    pick lang
        ("Laiva on liian iso QR-koodiksi (linkissä " ++ String.fromInt length ++ " merkkiä, enintään " ++ String.fromInt limit ++ "). Kopioi linkki ja avaa se puhelimella.")
        ("This ship is too big for a QR code (its link has " ++ String.fromInt length ++ " characters, at most " ++ String.fromInt limit ++ "). Copy the link and open it on your phone.")


{-| Button of the hulls drawer that opens the camera to scan a build.
-}
qrScanButton : Language -> String
qrScanButton lang =
    pick lang "Skannaa QR" "Scan QR"


{-| Notice after a scanned build was opened in the editor.
-}
qrScanOpened : Language -> String
qrScanOpened lang =
    pick lang "Skannattu laiva avattu" "Scanned ship opened"


{-| A scanned code is a Brick Racer link.
-}
qrScanRacerLink : Language -> String
qrScanRacerLink lang =
    pick lang "Tämä QR-koodi on Pienajojen linkki, ei laiva. Skannaa Maata näkyvissä! -pelin laivan koodi." "This QR code is a Brick Racer link, not a ship. Scan a ship shared from Brick Sails."


{-| A scanned code is a Brick Play link.
-}
qrScanPlayLink : Language -> String
qrScanPlayLink lang =
    pick lang "Tämä QR-koodi on Rakenna-sovelluksen linkki, ei laiva. Skannaa Maata näkyvissä! -pelin laivan koodi." "This QR code is a Brick Play link, not a ship. Scan a ship shared from Brick Sails."


{-| A scanned code is a room invitation, not a build.
-}
qrScanRoomLink : Language -> String
qrScanRoomLink lang =
    pick lang "Tämä QR-koodi on huoneen kutsu, ei laiva. Liity huoneeseen satamasta." "This QR code is a room invitation, not a ship. Join rooms from the shipyard."


{-| A code scanned for the shipyard's room field holds no room code of this
game.
-}
qrScanNotARoom : Language -> String
qrScanNotARoom lang =
    pick lang "Tässä QR-koodissa ei ole huoneen koodia. Skannaa kaverin huoneen QR-koodi." "This QR code holds no room code. Scan a friend's room QR code."


{-| A scanned code holds no build link.
-}
qrScanNotABuild : Language -> String
qrScanNotABuild lang =
    pick lang "QR-koodissa ei ole laivan rakennuslinkkiä." "That QR code holds no ship build link."


{-| A scanned build link that cannot be read, or is not a boat that sails.
-}
qrScanNotAShip : Language -> String
qrScanNotAShip lang =
    pick lang "Skannattu rakennelma ei ole purjehtiva laiva." "The scanned build is not a ship that can sail."


{-| The camera of the QR scanner could not be opened.
-}
qrCameraFailed : Language -> String
qrCameraFailed lang =
    pick lang "Kameraa ei saatu auki." "The camera could not be opened."



-- HULLS DRAWER: READY-MADE HULLS AND OPENING A SHARED BUILD


{-| Subtitle of the starter hull cards, below the saved builds.
-}
readyMadeHulls : Language -> String
readyMadeHulls lang =
    pick lang "Valmiit runkopohjat" "Ready-made hulls"


{-| Placeholder of the hulls drawer's text field for a shared build.
-}
pastePlaceholder : Language -> String
pastePlaceholder lang =
    pick lang "Liitä rakennuslinkki (#b/...) tai LDraw (.ldr / .mpd) -teksti..." "Paste a build link (#b/...) or LDraw (.ldr / .mpd) text..."


{-| Button that opens the build pasted into the text field.
-}
openPasted : Language -> String
openPasted lang =
    pick lang "Avaa" "Open"


{-| Label of the hulls drawer's button that opens a build from the clipboard.
-}
pasteFromClipboard : Language -> String
pasteFromClipboard lang =
    pick lang "Liitä laiva leikepöydältä (linkki tai LDraw-teksti)" "Paste a ship from the clipboard (link or LDraw text)"


{-| The browser refused to let the game read the clipboard.
-}
clipboardDenied : Language -> String
clipboardDenied lang =
    pick lang
        "Leikepöydän lukeminen estettiin. Salli leikepöytä selaimen asetuksista tai liitä linkki tekstikenttään."
        "Reading the clipboard was blocked. Allow clipboard access in the browser settings or paste the link into the text field."


{-| The browser cannot read the clipboard at all.
-}
clipboardUnavailable : Language -> String
clipboardUnavailable lang =
    pick lang
        "Leikepöytää ei voi lukea tässä selaimessa. Liitä linkki tekstikenttään."
        "This browser cannot read the clipboard. Paste the link into the text field."


{-| The clipboard holds no text.
-}
clipboardEmpty : Language -> String
clipboardEmpty lang =
    pick lang "Leikepöydällä ei ole tekstiä." "The clipboard holds no text."



-- SHARE DIALOG (the ship editor's share tab)


{-| The top bar tab that opens the share dialog.
-}
shareTab : Language -> String
shareTab lang =
    pick lang "Jaa" "Share"


{-| Title of the share dialog.
-}
shareDialogTitle : Language -> String
shareDialogTitle lang =
    pick lang "Jaa laiva" "Share your ship"


{-| Label of the share dialog's read-only field with the build's link.
-}
shareCodeLabel : Language -> String
shareCodeLabel lang =
    pick lang "Laivan rakennuslinkki" "The ship's build link"


{-| Label of the icon button that copies the build's link.
-}
copyShareLink : Language -> String
copyShareLink lang =
    pick lang "Kopioi laivan linkki leikepöydälle" "Copy the ship's link to the clipboard"


{-| The share dialog's copy button.
-}
copyButton : Language -> String
copyButton lang =
    pick lang "Kopioi" "Copy"


{-| Shown after the build's link was copied.
-}
shareCopied : Language -> String
shareCopied lang =
    pick lang "Linkki kopioitu leikepöydälle" "Link copied to the clipboard"


{-| Button that downloads the build as a BrickLink Studio file.
-}
shareDownloadIo : Language -> String
shareDownloadIo lang =
    pick lang "Lataa BrickLink Studio -tiedostona (.io)" "Download as a BrickLink Studio file (.io)"


{-| Label of a dialog's close (X) button.
-}
closeDialog : Language -> String
closeDialog lang =
    pick lang "Sulje" "Close"


{-| Label of the room game HUD's icon button that shows the room's QR code.
-}
roomQrButton : Language -> String
roomQrButton lang =
    pick lang "Näytä huoneen QR-koodi" "Show the room QR code"


{-| Title of the room QR code dialog.
-}
roomQrTitle : Language -> String
roomQrTitle lang =
    pick lang "Kutsu mukaan" "Invite players"


{-| Caption under the room QR code, above the room code printed large.
-}
roomQrCaption : Language -> String
roomQrCaption lang =
    pick lang "Skannaa koodi puhelimella tai syötä huoneen koodi:" "Scan the code with a phone, or enter the room code:"


{-| The badge on the boat preview of a saved game.
-}
savedGameBadge : Language -> String
savedGameBadge lang =
    pick lang "Tallennettu peli" "Saved game"


{-| The set-sail button while a saved game waits: it continues that game.
-}
continueSavedGame : Language -> String
continueSavedGame lang =
    pick lang "Jatka peliä" "Continue game"


{-| The button that deletes the saved game.
-}
deleteSavedGame : Language -> String
deleteSavedGame lang =
    pick lang "Poista tallennettu peli" "Delete saved game"


{-| Title of the controls help modal in `Sails.HUD`.
-}
controlsTitle : Language -> String
controlsTitle lang =
    pick lang "Ohjaimet" "Controls"


{-| Key badge shown next to the cannon icon in the controls help modal.
-}
cannonKeyBadge : Language -> String
cannonKeyBadge lang =
    pick lang "F / Tykki" "F / Cannon"


{-| Accessible label for the phone-tilt steering hint row in the help modal.
-}
tiltToSteerLabel : Language -> String
tiltToSteerLabel lang =
    pick lang "Kallista puhelinta ohjataksesi" "Tilt phone to steer"


{-| Accessible label for the anchor-to-moor hint icon in the help modal.
-}
tapAnchorToMoorLabel : Language -> String
tapAnchorToMoorLabel lang =
    pick lang "Napauta ankkuria ankkuroituaksesi" "Tap anchor to moor"


{-| Label for pausing the animated boat preview in the shipyard hero.
-}
pausePreviewLabel : Language -> String
pausePreviewLabel lang =
    pick lang "Pysäytä esikatselun liike" "Pause preview motion"


{-| Label for resuming the animated boat preview in the shipyard hero.
-}
playPreviewLabel : Language -> String
playPreviewLabel lang =
    pick lang "Jatka esikatselun liikettä" "Resume preview motion"


{-| Live-region announcement once all boat bricks finish loading.
-}
bricksReadyLabel : Language -> String
bricksReadyLabel lang =
    pick lang "Laivan palikat valmiina" "Ship bricks ready"


{-| Accessible label for the generated archipelago nautical chart preview.
-}
nauticalChartLabel : Language -> String
nauticalChartLabel lang =
    pick lang "Saariston merikartta" "Archipelago nautical chart"


{-| Tooltip and accessible label for the harbour trade button.
-}
tradeButton : Language -> String
tradeButton lang =
    pick lang "Käy kauppaa" "Trade"


{-| Title of the harbour trading modal.
-}
tradeTitle : Language -> String
tradeTitle lang =
    pick lang "Satamakauppa" "Harbour Trade"


{-| Label on the highlighted primary confirmation button in the trading modal.
-}
tradeOkButton : Language -> String
tradeOkButton lang =
    pick lang "OK" "OK"


{-| Label for buying a good in the trading modal.
-}
tradeBuyLabel : Language -> String
tradeBuyLabel lang =
    pick lang "Osta" "Buy"


{-| Label for selling a good in the trading modal.
-}
tradeSellLabel : Language -> String
tradeSellLabel lang =
    pick lang "Myy" "Sell"


{-| Label for the ship's cargo hold in the trading modal.
-}
tradeCargoLabel : Language -> String
tradeCargoLabel lang =
    pick lang "Ruuma" "Cargo"


{-| Name of a tradeable good.
-}
goodName : Language -> Good -> String
goodName lang good =
    case good of
        Timber ->
            pick lang "Puu" "Timber"

        Spice ->
            pick lang "Mausteet" "Spice"

        Fish ->
            pick lang "Kala" "Fish"

        Stone ->
            pick lang "Kivi" "Stone"


{-| Tooltip and accessible label for the island plot builder button.
-}
buildPlotButton : Language -> Bool -> String
buildPlotButton lang isBuilt =
    if isBuilt then
        pick lang "Muokkaa rakennusta" "Edit building"

    else
        pick lang "Rakenna tontille" "Build on plot"


{-| Hint explaining that each brick placed on a plot costs one gold coin.
-}
brickCostHint : Language -> String
brickCostHint lang =
    pick lang "1 palikka = 1 kolikko" "1 brick = 1 coin"


{-| Accessible label and tooltip for the `?` help buttons.
-}
helpLabel : Language -> String
helpLabel lang =
    pick lang "Ohje" "Help"


{-| Sailing HUD help row on harbour trading.
-}
harbourTradeHelp : Language -> String
harbourTradeHelp lang =
    pick lang
        "Satamassa ankkurissa: T tai ”Käy kauppaa” avaa kaupan, ”OK” vahvistaa ehdotetun kaupan"
        "Anchored at a harbour: press T or tap Trade to open the market, OK for the suggested trade"


{-| Sailing HUD help row on ashore plot building.
-}
plotBuildHelp : Language -> String
plotBuildHelp lang =
    pick lang
        "Maissa tontilla: kävele tontin luo ja paina P rakentaaksesi (1 kolikko = 1 palikka)"
        "Ashore at a plot: walk to the plot and press P to build (1 coin = 1 brick)"


{-| Sailing HUD help row on desktop audio, restart, help, close and 2P keys.
-}
extraKeysHelp : Language -> String
extraKeysHelp lang =
    pick lang
        "Muut näppäimet: M äänet, N musiikki, R uusi matka, ? / H ohje, Esc sulje. 2P (P2): nuolet, ,/. purjeet, oikea Shift ankkuri, Enter tykit, / maihinnousu, ' kauppa"
        "More keys: M sound, N music, R restart, ? / H help, Esc close. 2P (P2): Arrows, ,/. sails, Right Shift anchor, Enter cannons, / land party, ' trade"


{-| Sailing HUD help row describing Xbox / standard gamepad controls.
-}
gamepadHelp : Language -> String
gamepadHelp lang =
    pick lang
        "Peliohjain (Xbox): vasen sauva ohjaa/kävelee, ylös/alas tai LB/RB purjeet, RT/X tykit, B ankkuri, A satama/kauppa tai maissa tontti, Y maihinnousu, Start/View ohje (View ankkurissa: telakalle)"
        "Controller (Xbox): Left stick steer/walk, up/down or LB/RB sails, RT/X cannons, B anchor, A dock/trade or plot ashore, Y land/board, Start/View help (View anchored: shipyard)"


{-| Sailing HUD help row on mobile forward/backward tilt to raise/lower sails.
-}
tiltSailHelp : Language -> String
tiltSailHelp lang =
    pick lang
        "Puhelimella: kallista eteen tai taakse nostaaksesi ja laskeaksesi purjeita; kallista sivulle tai käytä ohjausnappeja kääntymiseen"
        "On mobile: tilt forward or back to raise and lower sails; tilt sideways or use steer buttons to turn"


{-| Title of the Shipyard help modal.
-}
shipyardHelpTitle : Language -> String
shipyardHelpTitle lang =
    pick lang "Telakan ohje" "Shipyard help"


{-| Shipyard help row on choosing or building ships.
-}
shipyardShipsHelp : Language -> String
shipyardShipsHelp lang =
    pick lang
        "Valitse valmis vene tai rakenna ja muokkaa oma laivasi telakalla."
        "Pick a ready-made boat or build and edit your own ship."


{-| Shipyard help row on map seed, biome, season, weather and difficulty.
-}
shipyardMapHelp : Language -> String
shipyardMapHelp lang =
    pick lang
        "Vaihda kartan siemenluku, biomi, vuodenaika, sää ja vaikeustaso."
        "Change the map seed, biome, season, weather and difficulty."


{-| Shipyard help row on local 2P split-screen and multiplayer room sharing.
-}
shipyardMultiplayerHelp : Language -> String
shipyardMultiplayerHelp lang =
    pick lang
        "Pelaa yksin, kaksin jaetulla ruudulla (2P) tai jaa huonekoodi / QR-koodi verkkopeliin."
        "Play solo, 2-player local split screen (2P), or share a room code / QR link to sail online."


{-| Shipyard help row on continuing a saved voyage.
-}
shipyardContinueHelp : Language -> String
shipyardContinueHelp lang =
    pick lang
        "Jatka tallennettua merimatkaa tai aloita uusi purjehdus."
        "Continue your saved voyage or set sail on a new one."


{-| Shipyard help row summarizing Xbox controller bindings on the shipyard screen.
-}
shipyardControlsHelp : Language -> String
shipyardControlsHelp lang =
    pick lang
        "Peliohjain (Xbox): D-Pad/LS selaa, A valitse, X muokkaa laivaa, LB/RB P1/P2, View mykistä, B purjehtimaan, Start ohje."
        "Controller (Xbox): D-Pad/LS navigate, A select, X edit ship, LB/RB P1/P2, View mute, B focus Sail, Start help."


{-| Shipyard help row explaining local storage, link sharing and WebRTC signaling privacy.
-}
shipyardPrivacyHelp : Language -> String
shipyardPrivacyHelp lang =
    pick lang
        "Tietosuoja: Yksinpeli ja tallennukset pysyvät omalla laitteellasi, ja jakolinkit pakkaavat laivan osoitteen #-osaan. Verkkohuoneissa Cloudflaren välityspalvelin välittää vain salatun vertaisyhteyden (WebRTC, tarvittaessa salattu TURN) muodostuksen — mitään ei tallenneta palvelimelle, ja huone tyhjenee kun pelaajat poistuvat (tai 15 min kuluttua ilman isäntää)."
        "Privacy: Local play and saves stay on your device, and share links pack ships into the URL # fragment. Online rooms use Cloudflare signaling only for encrypted peer-to-peer WebRTC setup (and encrypted TURN if needed) — nothing is stored on the server, and rooms clear on leave (or after 15 min without a host)."


{-| Title of the Builder help modal.
-}
buildHelpTitle : Language -> String
buildHelpTitle lang =
    pick lang "Rakentajan ohje" "Builder help"


{-| Builder help row for `ShipMode` (hull, mast, sail, cannons).
-}
buildShipModeHelp : Language -> String
buildShipModeHelp lang =
    pick lang
        "Laivatila: aloita rungosta ja lisää masto, purje sekä tykit purjehdusta varten."
        "Ship mode: start from a hull and add a mast, sail and cannons to set sail."


{-| Builder help row for `PlotMode` (`1 coin = 1 brick`, 4×4 or 6×6 foundation, bounds).
-}
buildPlotModeHelp : Language -> String
buildPlotModeHelp lang =
    pick lang
        "Tonttitila: 1 kolikko = 1 palikka (vapaassa rakennuksessa ilmaiset). Rakenna lukitun 4×4- tai 6×6-perustan päälle (enintään 24 levyä korkea)."
        "Plot mode: 1 coin = 1 brick (free in free-building mode). Build on the locked 4×4 or 6×6 stud foundation (up to 24 plates high)."


{-| Builder help row on touch/mouse camera, brick movement and keyboard controls.
-}
buildControlsHelp : Language -> String
buildControlsHelp lang =
    pick lang
        "Vedä palikkaa siirtääksesi, tyhjää tilaa panoroidaksesi, kahta sormea tai oikeaa painiketta kierrätäksesi, nipistä/rullaa zoomaa, kaksoisnapauta siirtotilaa varten. Näppäimet: Ctrl+Z/Y kumoa/uudelleen, Ctrl+C/X/V/D/A, WASD/QE, nuolet, Delete/Backspace, Esc."
        "Drag a brick to move, empty space to pan, two fingers or right drag to orbit, pinch/wheel to zoom, double-tap for Move Mode. Keys: Ctrl+Z/Y undo/redo, Ctrl+C/X/V/D/A, WASD/QE, Arrows, Delete/Backspace, Esc."


{-| Builder help row on Xbox / standard gamepad controls.
-}
buildGamepadHelp : Language -> String
buildGamepadHelp lang =
    pick lang
        "Peliohjain (Xbox): RS kamera, R3 sovita/lukko, LT/RT zoom tai laske/nosta, LS siirrä tai selaa palikoita & ryhmiä, D-Pad osa & väri, A lisää, B poista valinta, X poista/tee uudelleen, Y käännä (+suunta: 4-suuntakääntö) tai valitse viimeisin, View kopioi/kumoa, L3 askel, LB/RB välilehdet, Start ohje"
        "Controller (Xbox): RS orbit, R3 fit/lock, LT/RT zoom or lower/raise, LS nudge or cycle bricks & categories, D-Pad part & colour, A add, B deselect, X delete/redo, Y turn (+dir: 4-way turn/tip) or reselect, View duplicate/undo, L3 step, LB/RB tabs, Start help"


{-| Solo 1-player mode toggle label.
-}
soloModeLabel : Language -> String
soloModeLabel lang =
    pick lang "Yksinpurjehdus (1P)" "Solo (1P)"


{-| Local 2-player hot-seat split-screen toggle label.
-}
hotSeatModeLabel : Language -> String
hotSeatModeLabel lang =
    pick lang "Jaettu ruutu (2P)" "Hot seat (2P)"


{-| Player 1 slot label in 2-player hot-seat mode.
-}
playerOneLabel : Language -> String
playerOneLabel lang =
    pick lang "Pelaaja 1" "Player 1"


{-| Player 2 slot label in 2-player hot-seat mode.
-}
playerTwoLabel : Language -> String
playerTwoLabel lang =
    pick lang "Pelaaja 2" "Player 2"


{-| Toggle label for situational rule-of-fourths camera framing (`first`/`last` fourth).
-}
fourthFramingLabel : Language -> String
fourthFramingLabel lang =
    pick lang "Neljännesrajaus" "Rule-of-fourths framing"


{-| Heading of the Shipyard Settings / Configuration panel.
-}
configHeading : Language -> String
configHeading lang =
    pick lang "Asetukset" "Settings"


{-| Fullscreen toggle button label when entering fullscreen.
-}
fullscreenLabel : Language -> String
fullscreenLabel lang =
    pick lang "Koko näyttö" "Fullscreen"


{-| Fullscreen toggle button label when exiting fullscreen.
-}
exitFullscreenLabel : Language -> String
exitFullscreenLabel lang =
    pick lang "Poistu koko näytöstä" "Exit fullscreen"


{-| Status label when rule-of-fourths camera framing is off (centered framing).
-}
fourthFramingOffLabel : Language -> String
fourthFramingOffLabel lang =
    pick lang "Keskellä" "Centered"


{-| Toast shown when the other hot-seat player is already building on that plot.
-}
plotBusyToast : Language -> String
plotBusyToast lang =
    pick lang "Toinen pelaaja rakentaa tällä tontilla" "Other player is building on this plot"


{-| Accessible label for the Crew mode visualization SVG on the Shipyard screen.
-}
crewVisualLabel : Language -> String
crewVisualLabel lang =
    pick lang "Miehistöasetusten esikatselu" "Crew mode preview"


{-| Toggle label for player-vs-player (P2P) cannon shooting.
-}
pvpShootingLabel : Language -> String
pvpShootingLabel lang =
    pick lang "Pelaajien välinen ammunta" "Player-vs-player shooting"


{-| Status label when player-vs-player cannon shooting is disabled.
-}
pvpShootingOffLabel : Language -> String
pvpShootingOffLabel lang =
    pick lang "Yhteistyö (ei P2P-ammuntaa)" "Co-op (no PvP shooting)"


{-| Toggle label when 2-player hot-seat proximity merge/split is enabled.
-}
dynamicSplitLabel : Language -> String
dynamicSplitLabel lang =
    pick lang "Dynaaminen jaettu ruutu" "Dynamic split screen"


{-| Status label when 2-player hot-seat screens are always split.
-}
alwaysSplitLabel : Language -> String
alwaysSplitLabel lang =
    pick lang "Aina jaettu ruutu" "Always split screen"


{-| Toggle label for unsinkable hull (kid / explorer mode).
-}
unsinkableHullLabel : Language -> String
unsinkableHullLabel lang =
    pick lang "Uppoamaton runko" "Unsinkable hull"


{-| Toggle label and badge copy for free island plot building (unlimited brick budget).
-}
freeBuildingLabel : Language -> String
freeBuildingLabel lang =
    pick lang "Vapaa rakentaminen" "Free building"


{-| Label for the graphics quality cycling control.
-}
qualityModeLabel : Language -> String
qualityModeLabel lang =
    pick lang "Grafiikka" "Graphics"


{-| Label for automatic adaptive graphics quality.
-}
qualityAutoLabel : Language -> String
qualityAutoLabel lang =
    pick lang "Automaattinen" "Auto"


{-| Label for the High graphics quality tier.
-}
qualityHighLabel : Language -> String
qualityHighLabel lang =
    pick lang "Korkea" "High"


{-| Label for the Balanced graphics quality tier.
-}
qualityBalancedLabel : Language -> String
qualityBalancedLabel lang =
    pick lang "Tasapainoinen" "Balanced"


{-| Label for the Low graphics quality tier.
-}
qualityLowLabel : Language -> String
qualityLowLabel lang =
    pick lang "Kevyt" "Low"


{-| Combined status text for the active graphics quality mode (plus the active
tier in parentheses when `auto` is selected).
-}
qualityStatusLabel : Language -> String -> String -> String
qualityStatusLabel lang modeLabel activeTierLabel =
    if modeLabel == qualityAutoLabel lang then
        qualityModeLabel lang ++ ": " ++ modeLabel ++ " (" ++ activeTierLabel ++ ")"

    else
        qualityModeLabel lang ++ ": " ++ modeLabel
