module BuildingHistoryTest exposing (suite)

{-| The ship editor and the building (plot) editor keep apart: the build
history holds ships only. A building is never saved into it, and a building
an older version saved there is moved to the building history at start-up, so
the shipyard never lists buildings as ships (and the building
editor never lists ships).
-}

import Expect
import Game.BuildHistory as BuildHistory
import I18n
import Main exposing (Flags, Msg(..))
import Pages.Build as Build
import Sails.Editor as Editor
import Sails.Ingest as Ingest
import Test exposing (Test, describe, test)


flagsWith : String -> Flags
flagsWith hash =
    { savedAudioMuted = True
    , savedLeaderboardJson = ""
    , ldrawBase = "https://catalog.palikkaharrastajat.fi/raw"
    , ldrawFallbackBase = "https://catalog.palikkaharrastajat.fi/raw"
    , initialHash = hash
    , predecodedInitialBytes = Nothing
    , language = "en"
    , supportsPointerEvents = True
    , baseUrl = "https://ohoi.palikkaharrastajat.fi/"
    , reducedMotion = False
    }


{-| A saved history holding one ship (on a starter hull) and one building (on
a 6 x 6 plot), in that order.
-}
mixedHistoryJson : String
mixedHistoryJson =
    case Editor.bases of
        hull :: _ ->
            let
                shipCode =
                    Ingest.encodeShipLink hull.document

                buildingCode =
                    Ingest.encodeShipLink (Editor.plotBaseFor ( 6, 6 )).document
            in
            BuildHistory.empty
                |> BuildHistory.record { code = buildingCode, base = "plot-6x6", parts = 1, savedAt = 0, session = 1 }
                |> BuildHistory.record { code = shipCode, base = hull.id, parts = 1, savedAt = 0, session = 2 }
                |> BuildHistory.toJson

        [] ->
            Debug.todo "a starter hull"


suite : Test
suite =
    describe "the build history keeps ships and buildings apart"
        [ test "a building is not a ship builder's history" <|
            \_ ->
                Build.initPlot
                    { ldrawBase = ""
                    , ldrawFallbackBase = ""
                    , supportsPointerEvents = True
                    , language = I18n.En
                    , width = 390
                    , height = 844
                    }
                    { plotId = "test-plot"
                    , budgetCoins = 10
                    , existingBricks = 0
                    , footprintStuds = ( 6, 6 )
                    , maxHeightPlates = 24
                    }
                    Nothing
                    |> Tuple.first
                    |> Build.isShipMode
                    |> Expect.equal False
        , test "loading the saved history drops the buildings from it" <|
            \_ ->
                let
                    start =
                        Tuple.first (Main.init (flagsWith ""))

                    loaded =
                        Tuple.first (Main.update (BuildHistoryLoaded mixedHistoryJson) start)

                    shipIds =
                        List.map .base (BuildHistory.entries loaded.buildHistory)
                in
                shipIds |> Expect.equal [ hullId ]
        , test "the saved buildings load into the building history" <|
            \_ ->
                let
                    buildingCode =
                        Ingest.encodeShipLink (Editor.plotBaseFor ( 6, 6 )).document

                    json =
                        BuildHistory.empty
                            |> BuildHistory.record { code = buildingCode, base = "plot-6x6", parts = 1, savedAt = 0, session = 1 }
                            |> BuildHistory.toJson

                    start =
                        Tuple.first (Main.init (flagsWith ""))

                    loaded =
                        Tuple.first (Main.update (PlotHistoryLoaded json) start)
                in
                List.map .base (BuildHistory.entries loaded.plotHistory)
                    |> Expect.equal [ "plot-6x6" ]
        , test "buildings saved in the ships' history move to the building history at start-up" <|
            \_ ->
                let
                    start =
                        Tuple.first (Main.init (flagsWith ""))

                    afterShips =
                        Tuple.first (Main.update (BuildHistoryLoaded mixedHistoryJson) start)

                    afterBuildings =
                        Tuple.first (Main.update (PlotHistoryLoaded (BuildHistory.toJson BuildHistory.empty)) afterShips)
                in
                Expect.all
                    [ \m -> List.map .base (BuildHistory.entries m.plotHistory) |> Expect.equal [ "plot-6x6" ]
                    , \m -> List.map .base (BuildHistory.entries m.buildHistory) |> Expect.equal [ hullId ]
                    , \m -> m.legacyBuildings |> Expect.equal []
                    ]
                    afterBuildings
        ]


hullId : String
hullId =
    List.head Editor.bases |> Maybe.map .id |> Maybe.withDefault ""
