module LandWalkTest exposing (suite)

{-| The land party on foot (`Sails.LandParty.step` and `Pages.Sail`): it
may walk once it has landed, walks with W / S, Up / Down or the HUD's held
Walk button, turns with A / D, Left / Right or the steering buttons, stays
on its island within `LandParty.walkShare` of the radius, and leaves the
anchored ship, its sails and its cannons alone.
-}

import Browser.Events
import Dict
import Expect
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Json.Encode as Encode
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.HUD exposing (Side(..))
import Sails.IslandMesh as IslandMesh
import Sails.LandParty as LandParty exposing (Party(..), Stage(..))
import Sails.Physics as Physics
import Sails.Types exposing (Island, IslandRole(..))
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


fresh : SailModel
fresh =
    Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing { available = False, enabled = False } 800 600


besideIsland : Island -> Vec3
besideIsland isl =
    vec3 (isl.x + isl.radius + Physics.boatRadius + 2) 0 isl.z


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


island : Island
island =
    Tuple.second landable


ground : LandParty.Ground
ground =
    fresh.islandMeshes
        |> List.drop (Tuple.first landable)
        |> List.head
        |> Maybe.map LandParty.groundOf
        |> Maybe.withDefault { island = island, obstacles = [] }


apply : List SailMsg -> SailModel -> SailModel
apply msgs m =
    List.foldl (\msg x -> Tuple.first (Sail.update msg x)) m msgs


{-| `s` seconds of 20 ms frames.
-}
seconds : Float -> List SailMsg
seconds s =
    List.repeat (round (s * 50)) (Tick 20)


{-| The party landed beside the landable island and on foot.
-}
onFoot : SailModel
onFoot =
    let
        state =
            fresh.state

        anchored =
            { fresh
                | state = { state | position = besideIsland island, speed = 0 }
                , anchored = True
                , cannonCooldown = 0
            }
    in
    apply (LandParty :: seconds 1.6) anchored


shoreOf : SailModel -> Maybe LandParty.Shore
shoreOf m =
    case m.landParty of
        Ashore shore ->
            Just shore

        Aboard ->
            Nothing


partyAt : SailModel -> { x : Float, z : Float }
partyAt m =
    shoreOf m
        |> Maybe.map (\s -> { x = Vec3.getX s.position, z = Vec3.getZ s.position })
        |> Maybe.withDefault { x = 1 / 0, z = 1 / 0 }


partyHeading : SailModel -> Float
partyHeading m =
    shoreOf m |> Maybe.map .heading |> Maybe.withDefault (1 / 0)


moved : SailModel -> SailModel -> Float
moved a b =
    let
        p =
            partyAt a

        q =
            partyAt b
    in
    sqrt ((p.x - q.x) ^ 2 + (p.z - q.z) ^ 2)


{-| The ship's place on the water (X, Z: the sea lifts it) and heading.
-}
ship : SailModel -> ( Float, Float, Float )
ship m =
    ( Vec3.getX m.state.position, Vec3.getZ m.state.position, m.state.heading )


fromCentre : Vec3 -> Float
fromCentre p =
    sqrt ((Vec3.getX p - island.x) ^ 2 + (Vec3.getZ p - island.z) ^ 2)


testId : String -> Selector.Selector
testId id =
    Selector.attribute (Attr.attribute "data-testid" id)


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


landingShore : LandParty.Shore
landingShore =
    shoreOf onFoot
        |> Maybe.withDefault
            { island = 0
            , stage = OnFoot
            , position = vec3 island.x 0 island.z
            , heading = 0
            , speed = 0
            , landingSpot = vec3 island.x 0 island.z
            , sinceLanded = 0
            , landFrom = vec3 island.x 0 island.z
            , returnTo = vec3 island.x 0 island.z
            }


suite : Test
suite =
    describe "Land party walking"
        [ describe "LandParty.step"
            [ test "landing turns to on foot after the landing time" <|
                \_ ->
                    let
                        landing =
                            { landingShore | stage = Landing, sinceLanded = 0 }

                        still =
                            { forward = False, back = False, turn = 0 }
                    in
                    ( (LandParty.step 1.0 still ground landing).stage
                    , (LandParty.step 1.0 still ground (LandParty.step 1.0 still ground landing)).stage
                    )
                        |> Expect.equal ( Landing, OnFoot )
            , test "the walk keys do not steer the party while still landing" <|
                \_ ->
                    let
                        landing =
                            { landingShore | stage = Landing, sinceLanded = 0 }
                    in
                    LandParty.step 0.5 { forward = True, back = False, turn = 1 } ground landing
                        |> Expect.equal (LandParty.step 0.5 { forward = False, back = False, turn = 0 } ground landing)
            , test "forward walks at the walking speed along the heading" <|
                \_ ->
                    let
                        start =
                            { landingShore | heading = 0 }

                        after =
                            LandParty.step 0.1 { forward = True, back = False, turn = 0 } { ground | obstacles = [] } start
                    in
                    Expect.within (Expect.Absolute 1.0e-6) (Vec3.getX start.position + 0.1 * LandParty.walkSpeed) (Vec3.getX after.position)
            , test "the party never leaves the island in 200 s of walking" <|
                \_ ->
                    let
                        walk k ( shore, worst ) =
                            let
                                next =
                                    LandParty.step 0.02 { forward = True, back = False, turn = sin (toFloat k / 300) } ground shore
                            in
                            ( next, max worst (fromCentre next.position) )

                        ( _, farthest ) =
                            List.foldl walk ( landingShore, 0 ) (List.range 1 10000)
                    in
                    Expect.atMost (LandParty.walkShare * island.radius + 1.0e-6) farthest
            , test "the party stands on the island's ground" <|
                \_ ->
                    let
                        after =
                            LandParty.step 3 { forward = True, back = False, turn = 0 } ground landingShore
                    in
                    Expect.within (Expect.Absolute 1.0e-6) (IslandMesh.groundHeight island (Vec3.getX after.position) (Vec3.getZ after.position)) (Vec3.getY after.position)
            , test "the party is pushed out of an obstacle in its way" <|
                \_ ->
                    let
                        start =
                            { landingShore | position = vec3 island.x 0 island.z, heading = 0 }

                        rock =
                            { x = island.x + 1, z = island.z, r = 0.8 }

                        after =
                            LandParty.step 0.4 { forward = True, back = False, turn = 0 } { ground | obstacles = [ rock ] } start
                    in
                    Expect.atLeast (rock.r - 1.0e-6) (sqrt ((Vec3.getX after.position - rock.x) ^ 2 + (Vec3.getZ after.position - rock.z) ^ 2))
            , test "the party inside an obstacle off its centre is pushed out the way it came" <|
                \_ ->
                    let
                        start =
                            { landingShore | position = vec3 island.x 0 island.z, heading = 0 }

                        -- 0.4 s at the walking speed ends 1 m along +X,
                        -- inside the rock but off its centre.
                        rock =
                            { x = island.x + 1.2, z = island.z + 0.3, r = 0.8 }

                        walkedTo =
                            { x = island.x + 0.4 * LandParty.walkSpeed, z = island.z }

                        along =
                            sqrt ((walkedTo.x - rock.x) ^ 2 + (walkedTo.z - rock.z) ^ 2)

                        after =
                            LandParty.step 0.4 { forward = True, back = False, turn = 0 } { ground | obstacles = [ rock ] } start
                    in
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 1.0e-6) (rock.x + (walkedTo.x - rock.x) / along * rock.r) (Vec3.getX after.position)
                        , \_ -> Expect.within (Expect.Absolute 1.0e-6) (rock.z + (walkedTo.z - rock.z) / along * rock.r) (Vec3.getZ after.position)
                        ]
                        ()
            ]
        , describe "On the voyage"
            [ test "about 1.5 s after landing the party is on foot" <|
                \_ -> shoreOf onFoot |> Maybe.map .stage |> Expect.equal (Just OnFoot)
            , test "holding forward moves the party and not the ship" <|
                \_ ->
                    let
                        walked =
                            apply (KeyDown "KeyW" :: seconds 1) onFoot
                    in
                    Expect.all
                        [ \_ -> Expect.greaterThan 1.5 (moved onFoot walked)
                        , \_ -> Expect.equal (ship onFoot) (ship walked)
                        , \_ -> Expect.equal onFoot.sailLevel walked.sailLevel
                        , -- The hull as after the same second standing still.
                          \_ -> Expect.equal ( True, True ) ( walked.anchored, walked.hull == (apply (seconds 1) onFoot).hull )
                        ]
                        ()
            , test "Up and S / Down walk too, and the sails stay as they are" <|
                \_ ->
                    let
                        up =
                            apply (KeyDown "ArrowUp" :: seconds 1) onFoot

                        back =
                            apply (KeyDown "KeyS" :: seconds 1) onFoot

                        down =
                            apply (KeyDown "ArrowDown" :: seconds 1) onFoot
                    in
                    Expect.all
                        [ \_ -> Expect.greaterThan 1.5 (moved onFoot up)
                        , \_ -> Expect.greaterThan 1.5 (moved onFoot back)
                        , \_ -> Expect.greaterThan 1.5 (moved onFoot down)
                        , \_ -> Expect.equal [ onFoot.sailLevel, onFoot.sailLevel, onFoot.sailLevel ] [ up.sailLevel, back.sailLevel, down.sailLevel ]
                        ]
                        ()
            , test "turning changes the party's heading and not the ship's" <|
                \_ ->
                    let
                        keys =
                            apply (KeyDown "KeyA" :: seconds 1) onFoot

                        button =
                            apply (Steer Right True :: seconds 1) onFoot
                    in
                    Expect.all
                        [ \_ -> Expect.greaterThan 45 (partyHeading keys - partyHeading onFoot)
                        , \_ -> Expect.greaterThan 45 (partyHeading onFoot - partyHeading button)
                        , \_ -> Expect.equal (ship onFoot) (ship keys)
                        , \_ -> Expect.equal (ship onFoot) (ship button)
                        ]
                        ()
            , test "walking stops when the keys are released" <|
                \_ ->
                    let
                        released =
                            apply (KeyDown "KeyW" :: seconds 0.5 ++ [ KeyUp "KeyW" ]) onFoot

                        later =
                            apply (seconds 1) released
                    in
                    ( moved released later, released.keyWalkForward ) |> Expect.equal ( 0, False )
            , test "the party walking straight out stops at the island's edge" <|
                \_ ->
                    let
                        -- Turned to face away from the island's centre
                        -- (heading 0 along +X, 90 along -Z) and walked
                        -- forward far beyond the rim. No ships about, so no
                        -- pirate band lands to catch the party in those 30 s
                        -- (`LandPirateTest`).
                        outward =
                            case onFoot.landParty of
                                Ashore shore ->
                                    let
                                        p =
                                            partyAt onFoot
                                    in
                                    { onFoot | pirates = [], landParty = Ashore { shore | heading = atan2 (island.z - p.z) (p.x - island.x) * 180 / pi } }

                                Aboard ->
                                    onFoot

                        walked =
                            apply (KeyDown "KeyW" :: seconds 30) outward
                    in
                    shoreOf walked
                        |> Maybe.map (.position >> fromCentre)
                        |> Maybe.withDefault (1 / 0)
                        |> Expect.within (Expect.Absolute 1.0e-3) (LandParty.walkShare * island.radius)
            , test "the cannons stay blocked while walking" <|
                \_ ->
                    let
                        m =
                            apply [ KeyDown "KeyW", FireCannons, KeyDown "KeyF", PointerFire { x = 400, y = 300, pointerType = "touch" } ] onFoot
                    in
                    ( List.length m.cannonballs, m.cannonCooldown ) |> Expect.equal ( 0, 0 )
            , test "the Walk button walks while held and stops when let go" <|
                \_ ->
                    let
                        held =
                            apply (Walk True :: seconds 1) onFoot

                        letGo =
                            apply (Walk False :: seconds 1) held
                    in
                    ( moved onFoot held > 1.5, moved held letGo ) |> Expect.equal ( True, 0 )
            , test "the walk keys do nothing aboard" <|
                \_ ->
                    let
                        aboard =
                            apply (ReturnToShip :: seconds 10 ++ [ Walk True ]) onFoot
                    in
                    ( aboard.touchWalk, aboard.keyWalkForward ) |> Expect.equal ( False, False )
            , test "losing the graphics lets go of the walk" <|
                \_ ->
                    let
                        lost =
                            apply [ KeyDown "KeyW", KeyDown "KeyS", Walk True, GraphicsLost ] onFoot
                    in
                    ( lost.keyWalkForward, lost.keyWalkBack, lost.touchWalk ) |> Expect.equal ( False, False, False )
            , test "the Walk button waits while the graphics are lost" <|
                \_ -> (apply [ GraphicsLost, Walk True ] onFoot).touchWalk |> Expect.equal False
            , test "a hidden tab lets go of the walk" <|
                \_ ->
                    let
                        hidden =
                            apply [ KeyDown "KeyW", Walk True, VisibilityChanged Browser.Events.Hidden ] onFoot
                    in
                    ( hidden.keyWalkForward, hidden.touchWalk ) |> Expect.equal ( False, False )
            , test "the window losing focus lets go of the walk and the steering" <|
                \_ ->
                    let
                        blurred =
                            apply [ KeyDown "KeyW", KeyDown "KeyS", KeyDown "KeyA", KeyDown "KeyD", Walk True, Steer Left True, Steer Right True, WindowBlurred ] onFoot
                    in
                    ( ( blurred.keyWalkForward, blurred.keyWalkBack, blurred.touchWalk )
                    , ( blurred.keyLeft, blurred.keyRight )
                    , ( blurred.touchLeft, blurred.touchRight )
                    )
                        |> Expect.equal ( ( False, False, False ), ( False, False ), ( False, False ) )
            ]
        , describe "HUD"
            [ test "the Walk button is a hold control ashore" <|
                \_ ->
                    Expect.all
                        [ \_ -> view onFoot |> Query.find [ testId "walk-button" ] |> Event.simulate (Event.custom "pointerdown" Encode.null) |> Event.expect (Walk True)
                        , \_ -> view onFoot |> Query.find [ testId "walk-button" ] |> Event.simulate (Event.custom "pointerup" Encode.null) |> Event.expect (Walk False)
                        , \_ -> view onFoot |> Query.find [ testId "walk-button" ] |> Event.simulate (Event.custom "touchend" Encode.null) |> Event.expect (Walk False)
                        ]
                        ()
            , test "the Walk button is hidden on a computer, as the fire button" <|
                \_ -> view onFoot |> Query.find [ testId "walk-button" ] |> Query.has [ Selector.classes [ "hidden", "pointer-coarse:flex" ] ]
            , test "the Walk button is not there aboard" <|
                \_ -> view (apply (ReturnToShip :: seconds 10) onFoot) |> Query.findAll [ testId "walk-button" ] |> Query.count (Expect.equal 0)
            , test "the steering buttons show ashore and hide back aboard at anchor" <|
                \_ ->
                    Expect.all
                        [ \_ -> view onFoot |> Query.findAll [ Selector.attribute (Attr.attribute "data-steer" "right") ] |> Query.count (Expect.equal 1)
                        , \_ -> view (apply (ReturnToShip :: seconds 10) onFoot) |> Query.findAll [ Selector.attribute (Attr.attribute "data-steer" "right") ] |> Query.count (Expect.equal 0)
                        ]
                        ()
            , test "back aboard a held steering button is let go" <|
                \_ -> (apply [ Steer Left True, ReturnToShip ] onFoot).touchLeft |> Expect.equal False
            , test "the help lists the walk keys" <|
                \_ ->
                    view { onFoot | showHelp = True, viewportWidth = 1280 }
                        |> Query.find [ testId "help-walk-keys" ]
                        |> Query.has [ Selector.text "W / S or Up / Down to walk, A / D or Left / Right to turn" ]
            ]
        ]
