module LandPartyPageTest exposing (suite)

{-| The land party on the voyage page (`Pages.Sail`): the HUD's "Land party"
button shows only when the party may land, `LandParty` puts it ashore at the
landing site of the nearest island, `ReturnToShip` brings it back on board,
and while it is ashore the anchor stays down and the cannons and sails do
nothing. The party's microfigures (`Sails.Render.crewFigure`) are three
bricks each, with a hat of its own colour, and legal brick stacks.
-}

import Dict
import EmbeddedParts
import Expect
import Html.Attributes as Attr
import I18n exposing (Language(..))
import LDraw.Document as Document
import Math.Matrix4 as Mat4
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.HUD exposing (Side(..))
import Sails.I18n as T
import Sails.LandParty as LandParty exposing (Party(..), Stage(..))
import Sails.Physics as Physics
import Sails.Render as Render
import Sails.Types exposing (Island, IslandRole(..))
import Set
import Studio.Health as Health
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


fresh : SailModel
fresh =
    Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing { available = False, enabled = False } 800 600


{-| A spot due east of an island, just beyond the rock the boat bumps off.
-}
besideIsland : Island -> Vec3
besideIsland isl =
    vec3 (isl.x + isl.radius + Physics.boatRadius + 2) 0 isl.z


{-| The first island one may land on whose spot beside it has that island
as the nearest, with its index.
-}
landable : ( Int, Island )
landable =
    fresh.course.islands
        |> List.indexedMap Tuple.pair
        |> List.filter
            (\( i, isl ) ->
                isl.role
                    /= Skerry
                    && (LandParty.landingIsland fresh.course.islands (besideIsland isl) |> Maybe.map Tuple.first)
                    == Just i
            )
        |> List.head
        |> Maybe.withDefault ( 0, { x = 0, z = 0, radius = 1, height = 1, role = HarbourIsle } )


{-| The ship lying beside the landable island, under way or at anchor.
-}
beside : Bool -> SailModel
beside anchored =
    let
        state =
            fresh.state
    in
    { fresh
        | state = { state | position = besideIsland (Tuple.second landable), speed = 0 }
        , anchored = anchored
        , cannonCooldown = 0
    }


apply : List SailMsg -> SailModel -> SailModel
apply msgs m =
    List.foldl (\msg x -> Tuple.first (Sail.update msg x)) m msgs


ashore : SailModel
ashore =
    apply [ LandParty ] (beside True)


{-| `s` seconds of 20 ms frames.
-}
seconds : Float -> List SailMsg
seconds s =
    List.repeat (round (s * 50)) (Tick 20)


{-| The party ashore, its landing walk over: on foot.
-}
onFoot : SailModel
onFoot =
    apply (seconds 1.6) ashore


{-| The party called back from on foot and walked back on board (the walk
from the landing site to the ship's side is well under 10 s).
-}
backAboard : SailModel
backAboard =
    apply (ReturnToShip :: seconds 10) onFoot


shoreOf : SailModel -> Maybe LandParty.Shore
shoreOf m =
    case m.landParty of
        Ashore shore ->
            Just shore

        Aboard ->
            Nothing


isAshore : SailModel -> Bool
isAshore m =
    case m.landParty of
        Ashore _ ->
            True

        Aboard ->
            False


view : SailModel -> Query.Single SailMsg
view m =
    Sail.viewSail m
        { onReturnToShipyard = ReturnToShipyard
        , onRestartCourse = RestartCourse
        , onNewMap = NewMap
        , meshFor = \_ -> Nothing
        , remoteShip = \_ -> { mesh = Nothing, loading = False }
        , props = Dict.empty
        }
        |> Query.fromHtml


testId : String -> Selector.Selector
testId id =
    Selector.attribute (Attr.attribute "data-testid" id)


ariaLabel : String -> Selector.Selector
ariaLabel label =
    Selector.attribute (Attr.attribute "aria-label" label)


figureParts : Int -> List Document.Placement
figureParts i =
    Document.flattenedPlacements (Document.parse (Render.crewFigure i))


{-| Where a crew figure's stack centre (its parts' LDraw X and Z) lands in
the world after `Render.crewPlacement` at `x y z` facing `heading`. The
`dec:*` props are meshed with Y and Z negated (`flipYZ`), so the centre goes
through that flip first.
-}
figureCentreAt : Int -> Float -> Float -> Float -> Float -> { x : Float, y : Float, z : Float }
figureCentreAt i x y z heading =
    let
        ldraw =
            figureParts i
                |> List.head
                |> Maybe.map (\p -> Vec3.toRecord (Mat4.transform p.matrix (vec3 0 0 0)))
                |> Maybe.withDefault { x = 0, y = 0, z = 0 }
    in
    Mat4.transform (Render.crewPlacement x y z heading) (vec3 ldraw.x 0 -ldraw.z)
        |> Vec3.toRecord


{-| The ship in open water, away from the islands, under way.
-}
openSea : SailModel
openSea =
    let
        state =
            fresh.state
    in
    { fresh | state = { state | position = vec3 0 0 0, heading = 0, speed = 3 } }


{-| The heading after the messages and then 1 s of sailing.
-}
headingAfter : List SailMsg -> SailModel -> Float
headingAfter msgs m =
    (apply (msgs ++ List.repeat 50 (Tick 20)) m).state.heading


suite : Test
suite =
    describe "Land party on the voyage"
        [ describe "Land party button"
            [ test "shows beside a landable island at anchor" <|
                \_ -> view (beside True) |> Query.findAll [ testId "land-party-button" ] |> Query.count (Expect.equal 1)
            , test "hidden while under way" <|
                \_ -> view (beside False) |> Query.findAll [ testId "land-party-button" ] |> Query.count (Expect.equal 0)
            , test "hidden at anchor far from any island" <|
                \_ ->
                    let
                        m =
                            beside True

                        state =
                            m.state
                    in
                    view { m | state = { state | position = vec3 5000 0 5000 } }
                        |> Query.findAll [ testId "land-party-button" ]
                        |> Query.count (Expect.equal 0)
            , test "hidden once the party is ashore" <|
                \_ -> view ashore |> Query.findAll [ testId "land-party-button" ] |> Query.count (Expect.equal 0)
            , test "is an icon named \"Land party\" by its aria-label, with no visible text" <|
                \_ ->
                    view (beside True)
                        |> Query.find [ testId "land-party-button" ]
                        |> Expect.all
                            [ Query.has [ ariaLabel (T.landPartyButton En), Selector.attribute (Attr.title (T.landPartyHint En)), Selector.tag "svg" ]
                            , Query.hasNot [ Selector.text (T.landPartyButton En) ]
                            ]
            ]
        , describe "Landing"
            [ test "LandParty puts the party ashore, landing at the nearest island's landing site" <|
                \_ ->
                    case ashore.landParty of
                        Ashore shore ->
                            { island = shore.island, stage = shore.stage, position = shore.position, spot = shore.landingSpot }
                                |> Expect.equal
                                    { island = Tuple.first landable
                                    , stage = Landing
                                    , position = LandParty.shoreEdge (Tuple.second landable) (besideIsland (Tuple.second landable))
                                    , spot = LandParty.landingSite (Tuple.second landable) (besideIsland (Tuple.second landable))
                                    }

                        Aboard ->
                            Expect.fail "the party stayed aboard"
            , test "LandParty does nothing while under way" <|
                \_ -> (apply [ LandParty ] (beside False)).landParty |> Expect.equal Aboard
            , test "LandParty waits while the graphics are lost" <|
                \_ -> (apply [ GraphicsLost, LandParty ] (beside True)).landParty |> Expect.equal Aboard
            ]
        , describe "Returning"
            [ test "ReturnToShip brings the party back aboard after its walk" <|
                \_ -> backAboard.landParty |> Expect.equal Aboard
            , test "ReturnToShip works while the graphics are lost, the walk waiting for them" <|
                \_ ->
                    let
                        lost =
                            apply (GraphicsLost :: ReturnToShip :: seconds 3) onFoot
                    in
                    ( Maybe.map .stage (shoreOf lost), (apply (GraphicsRestored :: seconds 10) lost).landParty )
                        |> Expect.equal ( Just Returning, Aboard )
            , test "a restart brings the party back aboard" <|
                \_ -> (apply [ RestartCourse ] ashore).landParty |> Expect.equal Aboard
            ]
        , describe "While ashore"
            [ test "the anchor cannot be weighed" <|
                \_ ->
                    let
                        m =
                            apply [ DropAnchor, KeyDown "Space" ] ashore
                    in
                    ( m.anchored, isAshore m ) |> Expect.equal ( True, True )
            , test "the cannons do not fire" <|
                \_ ->
                    let
                        m =
                            apply [ FireCannons, KeyDown "KeyF", PointerFire { x = 400, y = 300, pointerType = "touch" } ] ashore
                    in
                    ( List.length m.cannonballs, m.cannonCooldown ) |> Expect.equal ( 0, 0 )
            , test "the sails do not change" <|
                \_ -> (apply [ RaiseSail, RaiseSail, LowerSail ] ashore).sailLevel |> Expect.equal ashore.sailLevel
            , test "KeyL starts returning to the ship in 1P mode" <|
                \_ ->
                    let
                        m =
                            apply [ KeyDown "KeyL" ] onFoot
                    in
                    Maybe.map .stage (shoreOf m) |> Expect.equal (Just Returning)
            , test "QuestionMark toggles help" <|
                \_ ->
                    let
                        opened =
                            apply [ KeyDown "QuestionMark" ] ashore

                        closed =
                            apply [ KeyDown "QuestionMark" ] opened
                    in
                    ( opened.showHelp, closed.showHelp ) |> Expect.equal ( True, False )
            , test "back aboard the anchor can be weighed again" <|
                \_ -> (apply [ DropAnchor ] backAboard).anchored |> Expect.equal False
            ]
        , describe "HUD while ashore"
            [ test "the return button shows only while ashore" <|
                \_ ->
                    Expect.all
                        [ \_ -> view ashore |> Query.findAll [ testId "return-ship-button" ] |> Query.count (Expect.equal 1)
                        , \_ -> view (beside True) |> Query.findAll [ testId "return-ship-button" ] |> Query.count (Expect.equal 0)
                        , \_ -> view backAboard |> Query.findAll [ testId "return-ship-button" ] |> Query.count (Expect.equal 0)
                        ]
                        ()
            , test "ashore the return button takes the anchor's place and Walk the fire button's" <|
                \_ ->
                    Expect.all
                        [ \_ -> view ashore |> Query.findAll [ testId "drop-anchor" ] |> Query.count (Expect.equal 0)
                        , \_ -> view ashore |> Query.findAll [ testId "fire-button" ] |> Query.count (Expect.equal 0)
                        , \_ -> view ashore |> Query.findAll [ testId "walk-button" ] |> Query.count (Expect.equal 1)
                        ]
                        ()
            , test "the return and walk buttons are icons named by their aria-labels, with no visible text" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            view ashore
                                |> Query.find [ testId "return-ship-button" ]
                                |> Expect.all
                                    [ Query.has [ ariaLabel (T.returnToShipButton En), Selector.attribute (Attr.title (T.returnToShipButton En)), Selector.tag "svg" ]
                                    , Query.hasNot [ Selector.text (T.returnToShipButton En) ]
                                    ]
                        , \_ ->
                            view ashore
                                |> Query.find [ testId "walk-button" ]
                                |> Expect.all
                                    [ Query.has [ ariaLabel (T.walkButton En), Selector.attribute (Attr.title (T.walkButton En)), Selector.tag "svg" ]
                                    , Query.hasNot [ Selector.text (T.walkButton En) ]
                                    ]
                        ]
                        ()
            , test "the anchor icon is named by what it does: drop under way, weigh at anchor" <|
                \_ ->
                    Expect.all
                        [ \_ -> view (beside False) |> Query.find [ testId "drop-anchor" ] |> Query.has [ ariaLabel (T.dropAnchor En), Selector.attribute (Attr.title (T.dropAnchor En)) ]
                        , \_ -> view (beside True) |> Query.find [ testId "drop-anchor" ] |> Query.has [ ariaLabel (T.weighAnchor En), Selector.attribute (Attr.title (T.weighAnchor En)) ]
                        ]
                        ()
            , test "the steering buttons hide at anchor with the party aboard" <|
                \_ ->
                    Expect.all
                        [ \_ -> view (beside True) |> Query.findAll [ Selector.attribute (Attr.attribute "data-steer" "left") ] |> Query.count (Expect.equal 0)
                        , \_ -> view (beside False) |> Query.findAll [ Selector.attribute (Attr.attribute "data-steer" "left") ] |> Query.count (Expect.equal 1)
                        ]
                        ()
            ]
        , describe "Held steering at anchor"
            [ test "a steer held when the anchor drops does not keep turning the boat once it is weighed" <|
                \_ ->
                    let
                        held =
                            apply [ Steer Left True, DropAnchor, DropAnchor ] openSea
                    in
                    Expect.all
                        [ \_ -> Expect.equal ( False, False ) ( held.touchLeft, held.anchored )
                        , \_ ->
                            Expect.within (Expect.Absolute 1.0e-6)
                                (headingAfter [ DropAnchor, DropAnchor ] openSea)
                                (headingAfter [ Steer Left True, DropAnchor, DropAnchor ] openSea)
                        , -- Without the anchor the held button does turn the boat.
                          \_ ->
                            Expect.greaterThan 1
                                (abs (headingAfter [ Steer Left True ] openSea - headingAfter [] openSea))
                        ]
                        ()
            , test "the steering buttons show again while the party is ashore, to turn it" <|
                \_ ->
                    view ashore |> Query.findAll [ Selector.attribute (Attr.attribute "data-steer" "left") ] |> Query.count (Expect.equal 1)
            ]
        , describe "Crew figures"
            [ test "each figure's stack centre stands at its placement point, at any heading" <|
                \_ ->
                    Expect.all
                        (List.concatMap
                            (\heading ->
                                List.indexedMap
                                    (\i _ ->
                                        \_ ->
                                            let
                                                c =
                                                    figureCentreAt i 12.5 3 -7.25 heading
                                            in
                                            Expect.lessThan 1.0e-4 (abs (c.x - 12.5) + abs (c.z + 7.25))
                                    )
                                    Render.crewHats
                            )
                            [ 0, degrees 37, degrees 90, degrees 200 ]
                        )
                        ()
            , test "three figures, each of three parts: body, yellow head and cone hat" <|
                \_ ->
                    List.indexedMap (\i _ -> figureParts i |> List.map (.part >> String.toLower)) Render.crewHats
                        |> Expect.equal (List.repeat 3 [ "3005.dat", "3062b.dat", "4589.dat" ])
            , test "the heads are yellow and the bodies one colour" <|
                \_ ->
                    List.indexedMap (\i _ -> figureParts i |> List.take 2 |> List.map .color) Render.crewHats
                        |> Set.fromList
                        |> Set.toList
                        |> List.map (List.drop 1)
                        |> Expect.equal [ [ 14 ] ]
            , test "every crew member's hat is a colour of its own" <|
                \_ ->
                    let
                        hats =
                            List.indexedMap (\i _ -> figureParts i |> List.filter (\p -> String.toLower p.part == "4589.dat") |> List.map .color) Render.crewHats
                                |> List.concat
                    in
                    ( List.length hats, Set.size (Set.fromList hats) ) |> Expect.equal ( 3, 3 )
            , test "each figure is registered as a prop" <|
                \_ ->
                    List.indexedMap (\i _ -> List.member ( Render.crewProp i, Render.crewFigure i ) (Render.propSources fresh.course.map)) Render.crewHats
                        |> Expect.equal [ True, True, True ]
            , test "Studio health finds no illegal overlaps or misalignments" <|
                \_ ->
                    List.indexedMap (\i _ -> Health.check EmbeddedParts.cache (Document.parse (Render.crewFigure i)) Set.empty) Render.crewHats
                        |> List.concat
                        |> Expect.equal []
            ]
        ]
