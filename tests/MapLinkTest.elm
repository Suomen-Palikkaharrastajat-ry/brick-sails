module MapLinkTest exposing (suite)

{-| Tests of map links (`#map=<code>`, alone or in front of a build).
-}

import Expect
import Game.MapParams as MapParams
import LDraw.Document as Document
import Main
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Ingest as Ingest
import Test exposing (Test, describe, test)


boreal : MapParams.MapParams
boreal =
    { biome = MapParams.Boreal, season = MapParams.Winter, weather = MapParams.Snow, seed = 48213 }


suite : Test
suite =
    describe "Map links"
        [ describe "links"
            [ test "a map link names its map" <|
                \_ ->
                    Expect.equal (Just boreal) (Ingest.mapFromHash "https://ohoi.palikkaharrastajat.fi/#map=boreal-winter-snow-48213")
            , test "a map alone is not a ship" <|
                \_ ->
                    Expect.equal False (Ingest.hasShipPayload (Ingest.encodeMapHash boreal Nothing))
            , test "a link without a map, or with a broken one, names none" <|
                \_ ->
                    Expect.equal [ Nothing, Nothing, Nothing ]
                        (List.map Ingest.mapFromHash [ "#b/abc", "#map=jungle-summer-clear-1", "" ])
            , test "a map and a build travel together and come back apart" <|
                \_ ->
                    let
                        doc =
                            Document.parse Boats.default.ldraw

                        link =
                            Ingest.encodeMapHash boreal (Just doc)
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (String.startsWith "#map=boreal-winter-snow-48213&b/" link)
                        , \_ -> Expect.equal (Just boreal) (Ingest.mapFromHash link)
                        , \_ -> Expect.equal True (Ingest.hasShipPayload link)
                        , \_ ->
                            Ingest.decodeShipInput Nothing link
                                |> Result.map (.document >> Document.flattenedPlacements >> List.length)
                                |> Expect.equal (Ok (List.length (Document.flattenedPlacements doc)))
                        ]
                        ()
            , test "the map is left out before a build is decoded" <|
                \_ ->
                    Expect.equal "model=abc&parts=" (Ingest.hashWithoutMap "#map=fell-summer-clear-3&model=abc&parts=")
            , test "a course's map and leaderboard key come from the map" <|
                \_ ->
                    let
                        course =
                            Archipelago.courseFor (Archipelago.generate boreal) 0
                    in
                    Expect.equal ( boreal, "g1:boreal-winter-snow-48213" ) ( course.map, course.id )
            , test "isBuildRoute detects #build and #build&b/ hashes" <|
                \_ ->
                    Expect.equal [ True, True, True, False ]
                        (List.map Ingest.isBuildRoute
                            [ "#build"
                            , "#build&b/abc123"
                            , "#map=boreal-winter-snow-48213&shipyard-build"
                            , "#map=boreal-winter-snow-48213&b/abc123"
                            ]
                        )
            , test "Main.init opens the ship builder directly on #build" <|
                \_ ->
                    let
                        ( model, _ ) =
                            Main.init
                                { savedAudioMuted = False
                                , savedLeaderboardJson = "[]"
                                , ldrawBase = ""
                                , ldrawFallbackBase = ""
                                , initialHash = "#build"
                                , predecodedInitialBytes = Nothing
                                , language = "fi"
                                , supportsPointerEvents = True
                                , baseUrl = "https://ohoi.palikkaharrastajat.fi/"
                                , reducedMotion = False
                                }
                    in
                    Expect.equal True (model.builder /= Nothing)
            ]
        ]
