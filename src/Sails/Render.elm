module Sails.Render exposing
    ( Draw
    , Props
    , RenderBoat
    , WorldScene
    , anchorChainEntities
    , ballEntity
    , bandFigure
    , bandProp
    , crewFigure
    , crewHats
    , crewPlacement
    , crewProp
    , ghostBoat
    , landX
    , landXProp
    , plotCameraToWorld
    , propDetailOptions
    , propSources
    , renderShipyard
    , renderWorld
    , sprayEntities
    , worldEntitiesWithClip
    )

{-| Draws the sailing world: the map's sea and sky, its islands dressed for
the biome and season (groves of trees, towns of houses along their paths,
rocks, farms; `Sails.IslandDressing`) with the fort, lighthouse or cairn on
the hub island, the harbour piers, the pirate arch
over the final harbour, the decoration on the water (coral reefs, a wreck,
sea arches), cannonballs, the towns and the treasure on
the islands, the toy boats, the land party of three microfigures while it
is ashore (`crewFigure`), the pirate band after it once landed
(`bandFigure`), the red X of each land treasure not dug up yet
(`landX`), and the weather (spray, rain or snow, and
lightning).

The boats are real brick models (`Sails.ShipMesh`), drawn with the brick
pipeline's plastic shader and edge shader. The props on and around the course
are brick models too, from catalog parts (`Game.BrickModels`, shared with Brick
Racer, and `Sails.Scenery` for the palms, the fort, the reefs, the wreck and
the pirate flags), built once (`Props`) and drawn per piece with
`Game.BrickProps`, stretched to the sizes the course and the physics use.
The sea, the sky, and the stepped 4-tier island terrain shells
(`Sails.IslandMesh`) have the shared brick look (`Game.BrickLook`). Only the
rings round the harbours, the rain and the lightning are
flat meshes. The towns and the treasure chest (`Sails.Scenery`) are brick
models drawn like the boats.

Everything in one canvas shares a single view and projection
(`Sails.OceanShader.Ctx`), so the depth buffer is consistent: the water hides
exactly the part of the hull below the waterline.

-}

import Array
import Dict exposing (Dict)
import Game.BrickLook as BrickLook
import Game.BrickModels as BrickModels
import Game.BrickProps as BrickProps exposing (PropModel)
import Game.MapParams exposing (MapParams)
import Game.Precipitation as Precipitation
import Game.Quality exposing (QualityTier(..))
import Html exposing (Html)
import Html.Attributes as Attr
import LDraw.Flex as Flex
import LDraw.Geometry as Geometry
import Math.Matrix4 as Mat4 exposing (Mat4)
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Math.Vector4 as Vec4 exposing (Vec4, vec4)
import Render.Camera as Camera exposing (Camera)
import Render.EdgeShader as EdgeShader
import Render.Instanced as Instanced
import Render.Mesh exposing (Vertex)
import Render.Scene exposing (Scene)
import Sails.Coins as Coins exposing (FlyingCoin)
import Sails.DamageMarks as DamageMarks
import Sails.Harbours as Harbours
import Sails.IslandDecor as IslandDecor
import Sails.IslandDressing as IslandDressing
import Sails.IslandGrid as IslandGrid
import Sails.IslandMesh as IslandMesh
import Sails.LandParty as LandParty
import Sails.OceanShader as Ocean exposing (Ctx, PropVertex)
import Sails.Physics as Physics
import Sails.Quality as Quality
import Sails.Scenery as Scenery
import Sails.ShipMesh exposing (ShipMesh)
import Sails.Structures as Structures
import Sails.Types
    exposing
        ( Cannonball
        , CombatImpact
        , Course
        , DecorKind(..)
        , Faction(..)
        , Island
        , IslandRole(..)
        , SailingState
        , StandardState(..)
        , Town
        , Treasure
        , Waypoint
        , isAtCitadel
        )
import Sails.Weather as Weather exposing (Conditions)
import Sails.World as World exposing (HubLandmark(..))
import Sails.Wreck as Wreck
import WebGL
import WebGL.Settings.Blend as Blend
import WebGL.Settings.DepthTest as DepthTest



-- PERFORMANCE


{-| Wake and bow-spray plates are drawn only for boats this near the camera
(metres). Farther off a 0.42 m foam plate is under about two pixels high, but
each still costs a draw call (eight per moving boat).
-}
wakeDrawRangeFor : Ctx -> Float
wakeDrawRangeFor ctx =
    (Quality.settings ctx.quality).wakeDist


smallPropRangeFor : Ctx -> Float
smallPropRangeFor ctx =
    (Quality.settings ctx.quality).smallPropDist


{-| Extra metres added to a boat's cull sphere (beyond its size) so its
hoisted standard and dropped anchor chain are never clipped at the screen edge.
-}
boatCullMargin : Float
boatCullMargin =
    4



-- PUBLIC


{-| The prop models built so far, by name (see `propSources`). Pieces whose
model is not built yet are not drawn.
-}
type alias Props =
    Dict String PropModel


{-| Every prop model the course uses for the given map, by name: load them with
`Game.BrickProps.refreshWith`. Registers the map's seasonal dressing
(`Sails.IslandDecor`) and gameplay props.
-}
propSources : MapParams -> List ( String, String )
propSources map =
    [ ( "buoy", BrickModels.buoy )
    , ( "beacon", BrickModels.beacon )
    , ( "fort", Scenery.fort )
    , ( "rock", BrickModels.rock )
    , ( "hayBale", BrickModels.hayBale )
    , ( "reef", Scenery.reef )
    , ( "wreck", Scenery.wreck )
    , ( "pirateFlag", Scenery.pirateFlag )
    , ( "pirateStandard", Scenery.pirateStandard )
    , ( "blueCoatStandard", Scenery.blueCoatStandard )
    , ( "redCoatStandard", Scenery.redCoatStandard )
    , ( "seabird", Scenery.seabird )
    , ( "cannonball", BrickModels.cannonball )
    , ( "splash", BrickModels.splash )
    , ( "plateRound", BrickModels.singlePart "6141.dat" )
    , ( "plateOpenRound", BrickModels.singlePart "85861.dat" )
    , ( "plate1x1", BrickModels.singlePart "3024.dat" )
    , ( "coin", BrickModels.singlePart "4073.dat" )
    , ( "3001.dat", BrickModels.singlePart "3001.dat" )
    , ( "3003.dat", BrickModels.singlePart "3003.dat" )
    , ( "92338-f1.dat", BrickModels.singlePart "92338-f1.dat" )
    ]
        ++ List.indexedMap (\i _ -> ( crewProp i, crewFigure i )) crewHats
        ++ List.map (\i -> ( bandProp i, bandFigure i )) (List.range 0 (LandParty.bandSize - 1))
        ++ [ ( landXProp, landX ) ]
        ++ IslandDecor.propSources (IslandDecor.lookFor map).snow


{-| Geometry detail options passed to `Game.BrickProps.refreshWith`: terrain
island blocks (`island-*`) use `FullStuds` and brick edge lines (`includeLines`)
so real catalog plates and bricks show round 3D studs and seams while skipping
underside hollows and conditional lines.
-}
propDetailOptions : String -> Geometry.DetailOptions
propDetailOptions name =
    if String.startsWith "island-" name then
        { flipYZ = True
        , trackInherit = True
        , studs = Geometry.FullStuds
        , includeHollows = False
        , includeLines = True
        , includeConditionals = False
        }

    else if String.startsWith "dec:" name then
        -- Island dressing stands on the ground: no undersides, box studs,
        -- and edge lines only on destructible buildings and plot markers
        -- (static dressing is merged without edges).
        { flipYZ = True
        , trackInherit = True
        , studs = Geometry.BoxStuds
        , includeHollows = False
        , includeLines = IslandDressing.isPlotMarker name || Structures.kindOfProp name /= Nothing
        , includeConditionals = False
        }

    else
        BrickProps.defaultDetailOptions


{-| A boat to draw: its brick geometry (`Nothing` while its parts are still
loading), its state, an optional sail colour override (used to tell
multiplayer boats apart), whether it is the phantom ghost vessel, whether
its anchor chain is dropped, and how many times its brick size it is drawn
(`scale`: 1 for every boat, the pirates too, see `Sails.Pirates.shipScale`,
so every ship's bricks are drawn 1:1 with the player's).
-}
type alias RenderBoat =
    { mesh : Maybe ShipMesh
    , state : SailingState
    , sailTint : Maybe Vec3
    , isGhost : Bool
    , anchored : Bool
    , scale : Float
    }


{-| A ghost boat vessel rendered with ethereal glowing trans-green spectral tint.
-}
ghostBoat : Maybe ShipMesh -> SailingState -> RenderBoat
ghostBoat mesh state =
    { mesh = mesh
    , state = state
    , sailTint = Just (vec3 0.18 0.98 0.52)
    , isGhost = True
    , anchored = False
    , scale = 1
    }


{-| Complete world snapshot needed to render the sailing archipelago (both for
the main sailing viewport and for an in-world embedded plot builder backdrop).
-}
type alias WorldScene =
    { course : Course
    , harboursVisited : List Int
    , boats : List RenderBoat
    , balls : List Cannonball
    , impacts : List CombatImpact
    , time : Float
    , weather : Conditions
    , scenery : String -> Maybe ShipMesh
    , treasureFound : List Int
    , props : Props
    , islandMeshes : IslandMesh.CourseMesh
    , debris : List Wreck.Piece
    , coins : List FlyingCoin
    , shipMeshOf : Wreck.Source -> Maybe ShipMesh
    , standards : List StandardState
    , harbourDamage : Harbours.Damage
    , structures : Structures.State
    , damageMarks : DamageMarks.Pool
    , landParty : LandParty.Party
    , remoteCrews : List LandParty.Shore
    , band : Maybe LandParty.Band
    , landTreasures : List LandParty.LandTreasure
    , quality : QualityTier
    , renderScale : Float
    }


{-| Convert a plot-local `Studio.Core` camera (in LDU, where the foundation
plate bottom is at render `Y = -8`) into world-meter coordinates and clip
planes matching `IslandMesh.placeItem` + `liftedModel`. Scaling `near`/`far` by
`Scenery.metersPerLdu` preserves identical NDC depth values across both passes.
-}
plotCameraToWorld : IslandDressing.PlotPlan -> Camera -> { eye : Vec3, target : Vec3, near : Float, far : Float }
plotCameraToWorld plot cam =
    let
        s =
            plot.spot

        scale =
            Scenery.metersPerLdu

        lduToWorld =
            Mat4.makeTranslate3 s.x s.y s.z
                |> Mat4.rotate (degrees s.bearing) (vec3 0 1 0)
                |> Mat4.scale3 scale scale scale
                |> Mat4.translate3 0 8 0
    in
    { eye = Mat4.transform lduToWorld (Camera.position cam)
    , target = Mat4.transform lduToWorld (Camera.lookTarget cam)
    , near = Camera.nearPlane cam * scale
    , far = Camera.farPlane cam * scale
    }


{-| Render the full voyage scene. The attributes go on the canvas itself
(the Sail page listens there for the WebGL context being lost and restored,
events that do not bubble).
-}
renderWorld :
    List (Html.Attribute msg)
    -> { eye : Vec3, target : Vec3 }
    -> WorldScene
    -> Int
    -> Int
    -> Html msg
renderWorld canvasAttributes cam scene width height =
    let
        ctx =
            Ocean.makeCtx cam scene.time width height
                |> Ocean.withQuality scene.quality
                |> Ocean.withCourse scene.course
                |> Ocean.withWeather scene.weather

        entities =
            worldEntitiesWithCtx ctx scene width height
    in
    canvasWith (Quality.antialiasEnabled ctx.quality scene.renderScale) canvasAttributes width height entities


{-| Build all 3D WebGL entities for the sailing archipelago using an explicit
perspective clip range (and zero earth curvature) so the world aligns seamlessly
behind an embedded `Studio.Core` plot builder sharing the same depth buffer.
-}
worldEntitiesWithClip :
    { eye : Vec3, target : Vec3, aspect : Float, near : Float, far : Float }
    -> WorldScene
    -> Int
    -> Int
    -> List WebGL.Entity
worldEntitiesWithClip cam scene width height =
    let
        ctx =
            Ocean.makeCtx { eye = cam.eye, target = cam.target } scene.time width height
                |> Ocean.withPerspective (Mat4.makePerspective Ocean.fovY cam.aspect cam.near cam.far)
                |> Ocean.withCurvature 0
                |> Ocean.withQuality scene.quality
                |> Ocean.withCourse scene.course
                |> Ocean.withWeather scene.weather
    in
    worldEntitiesWithCtx ctx scene width height


worldEntitiesWithCtx : Ctx -> WorldScene -> Int -> Int -> List WebGL.Entity
worldEntitiesWithCtx ctx scene width height =
    let
        pv =
            Ocean.propView ctx width height

        frustum =
            Instanced.frustumFromMatrix (Mat4.mul ctx.perspective ctx.view)

        maxViewDist =
            Ocean.visibility ctx

        inView center radius =
            Vec3.distance ctx.eye center
                <= maxViewDist
                + radius
                && Instanced.sphereInFrustum frustum center radius

        curveModel model =
            if ctx.curvature == 0 then
                model

            else
                let
                    pos =
                        Mat4.transform model (vec3 0 0 0)

                    dx =
                        Vec3.getX pos - Vec3.getX ctx.eye

                    dz =
                        Vec3.getZ pos - Vec3.getZ ctx.eye
                in
                Mat4.mul (Mat4.makeTranslate3 0 ((dx * dx + dz * dz) * ctx.curvature) 0) model

        drawProp name model tint =
            case Dict.get name scene.props of
                Just prop ->
                    BrickProps.draw pv (curveModel model) tint (edgeWidthAt ctx (Mat4.transform model (vec3 0 0 0))) prop

                Nothing ->
                    []

        withFit name fit at tint =
            case Dict.get name scene.props of
                Just prop ->
                    BrickProps.draw pv (curveModel (Mat4.mul at (fit prop))) tint (edgeWidthAt ctx (Mat4.transform at (vec3 0 0 0))) prop

                Nothing ->
                    []

        draw =
            { prop = drawProp, fitted = withFit }

        -- Boats, their wakes and debris off screen or past the fog cost
        -- nothing (`boatInView`, `wakeInView`).
        visibleBoats =
            List.filter (boatInView inView) scene.boats

        standardInView std =
            case std of
                AtSea _ pos _ ->
                    inView pos 5.5

                _ ->
                    False

        plateRound05 =
            Dict.get "plateRound" scene.props
                |> Maybe.map (\prop -> ( prop, BrickProps.fitWidth 0.5 prop ))

        wakeProps =
            { plateRound =
                Dict.get "plateRound" scene.props
                    |> Maybe.map (\prop -> ( prop, BrickProps.fitWidth 0.42 prop ))
            , plateOpenRound =
                Dict.get "plateOpenRound" scene.props
                    |> Maybe.map (\prop -> ( prop, BrickProps.fitWidth 0.42 prop ))
            }

        entities =
            [ Ocean.skyEntity ctx
            , Ocean.oceanEntity ctx
            ]
                ++ islandEntities inView ctx pv draw scene.props scene.course scene.islandMeshes
                ++ decorEntities inView ctx width height scene.scenery draw scene.course
                ++ seabirdFlockEntities inView draw scene.time scene.course
                ++ (if Structures.landmarkDown scene.structures then
                        []

                    else
                        lighthouseBeamEntity ctx scene.time scene.course scene.islandMeshes
                   )
                ++ townEntities inView ctx width height scene.scenery draw scene.islandMeshes scene.standards (Structures.townPiersDown scene.structures) scene.course.towns
                ++ List.concatMap (rubbleEntities inView draw) (Structures.rubble scene.structures)
                ++ treasureEntities inView ctx width height scene.scenery scene.time scene.treasureFound scene.course.treasures
                ++ landPartyEntities inView draw scene.course scene.landParty
                ++ List.concatMap (\shore -> landPartyEntities inView draw scene.course (LandParty.Ashore shore)) scene.remoteCrews
                ++ bandEntities inView draw scene.band
                ++ List.concatMap (landXEntities inView ctx draw) scene.landTreasures
                ++ List.concatMap (harbourEntities inView ctx width height scene.scenery draw scene.islandMeshes scene.harboursVisited scene.harbourDamage scene.course) scene.course.waypoints
                ++ List.concatMap (boatEntities ctx width height draw) visibleBoats
                ++ List.concatMap (standardAtSeaEntities ctx draw scene.time) (List.filter standardInView scene.standards)
                ++ List.concatMap (debrisEntities inView ctx width height draw scene.shipMeshOf) scene.debris
                ++ List.concatMap (ballEntity draw) (List.filter (\b -> inView b.position 1.5) scene.balls)
                ++ List.concatMap (impactEntity ctx pv plateRound05) (List.filter (\imp -> inView imp.position 3.0) scene.impacts)
                ++ DamageMarks.entities inView ctx scene.damageMarks
                ++ List.concatMap (coinEntity draw) (List.filter (\c -> inView c.position 0.8) scene.coins)
                ++ List.concatMap (sprayEntities ctx draw scene.time) (List.filter (wakeInView inView ctx) (List.take 1 scene.boats))
                ++ List.concatMap (wakeEntities ctx pv wakeProps scene.time) (List.filter (wakeInView inView ctx) visibleBoats)
                ++ boltEntities ctx scene.weather
                ++ rainEntities ctx scene.time scene.weather
    in
    entities


{-| Size of a boat as drawn (metres): its longer side, at its drawn scale.
-}
boatSize : RenderBoat -> Float
boatSize rb =
    case rb.mesh of
        Just mesh ->
            rb.scale * max mesh.lengthMeters mesh.heightMeters

        Nothing ->
            0


{-| Whether any of a boat (its hull, rig, standard and anchor chain) can be on
screen: a sphere round it as big as the whole boat, plus `boatCullMargin`.
-}
boatInView : (Vec3 -> Float -> Bool) -> RenderBoat -> Bool
boatInView inView rb =
    inView (Vec3.add rb.state.position (vec3 0 (0.3 * boatSize rb) 0)) (boatSize rb + boatCullMargin)


{-| Whether a boat's wake and spray are worth drawing: within `wakeDrawRange`
of the camera and in view (the wake trails under 6 m behind the boat).
-}
wakeInView : (Vec3 -> Float -> Bool) -> Ctx -> RenderBoat -> Bool
wakeInView inView ctx rb =
    Vec3.distance ctx.eye rb.state.position
        <= wakeDrawRangeFor ctx
        && inView rb.state.position (0.5 * boatSize rb + 7)


{-| One loose piece of a wrecked boat or smashed pier (see `Sails.Wreck`):
one of the model's own parts, drawn as it was built (`Sails.ShipMesh.parts`,
already in piece order, see `Sails.Wreck.shownParts`)
at the size the model was drawn, or a generic brick in its colour, at about
the scale of the boats' own bricks.
-}
debrisEntities : (Vec3 -> Float -> Bool) -> Ctx -> Int -> Int -> Draw -> (Wreck.Source -> Maybe ShipMesh) -> Wreck.Piece -> List WebGL.Entity
debrisEntities inView ctx width height draw shipMeshOf piece =
    let
        p =
            Vec3.toRecord piece.position

        -- A piece near the end of its time afloat shrinks away
        -- (`Sails.Wreck.size`).
        shrink =
            Wreck.size piece

        u =
            0.035 * shrink

        -- A ship's part is culled as if it were as big as its whole ship.
        reach =
            case piece.look of
                Wreck.Brick _ _ ->
                    1.5

                Wreck.ShipPart source _ ->
                    shipMeshOf source
                        |> Maybe.map (\m -> Wreck.sourceScale source * max m.lengthMeters m.heightMeters + 1)
                        |> Maybe.withDefault 0
    in
    if shrink <= 0 || not (inView piece.position reach) then
        []

    else
        case piece.look of
            Wreck.Brick part colour ->
                let
                    brickColor =
                        if colour == 20 then
                            vec3 0.18 0.98 0.52

                        else
                            BrickLook.colour colour
                in
                draw.prop part
                    (Mat4.makeTranslate3 p.x p.y p.z
                        |> rotY piece.yaw
                        |> rotX piece.tumble
                        |> Mat4.translate3 0 (12 * u) 0
                        |> Mat4.scale3 u u u
                    )
                    (tint3 brickColor)

            Wreck.ShipPart source index ->
                case shipMeshOf source of
                    Just mesh ->
                        case Array.get index mesh.parts of
                            Just part ->
                                let
                                    pivot =
                                        Vec3.toRecord part.pivot

                                    scale =
                                        Wreck.sourceScale source * shrink

                                    -- The part turns about its own centre, which
                                    -- is where the piece is; `linear` takes it to
                                    -- boat metres, as the whole boat is drawn, at
                                    -- the size the ship was drawn (a patrol
                                    -- ship's kind, `Sails.Pirates.shipScale`).
                                    pose =
                                        Mat4.makeTranslate3 p.x p.y p.z
                                            |> rotY piece.yaw
                                            |> rotX piece.tumble
                                            |> Mat4.scale3 scale scale scale

                                    model =
                                        Mat4.mul pose mesh.linear
                                            |> Mat4.translate3 (negate pivot.x) (negate pivot.y) (negate pivot.z)
                                in
                                brickPasses ctx width height (Vec3.distance ctx.eye piece.position) (vec4 1 1 1 0) model part.scene

                            Nothing ->
                                []

                    Nothing ->
                        []


{-| Shipyard preview: one boat on the water of the map's sea colours
(`Ocean.withMap`), seen from the side, slowly circling. Shows only the sea
while the boat's parts are loading.
-}
renderShipyard : MapParams -> Maybe ShipMesh -> Float -> Int -> Int -> Html msg
renderShipyard map mesh time width height =
    let
        aspect =
            toFloat (max 1 width) / toFloat (max 1 height)

        size =
            mesh
                |> Maybe.map (\m -> max m.lengthMeters (m.heightMeters * 0.8))
                |> Maybe.withDefault 5

        -- Pull back on narrow portrait screens so the whole boat fits.
        dist =
            if aspect < 1 then
                2.5 * size / max 0.45 aspect

            else
                2.4 * size

        boatMid =
            mesh |> Maybe.map (\m -> m.heightMeters * 0.32) |> Maybe.withDefault 1.6

        lookY =
            boatMid

        angle =
            time * 0.35

        cam =
            { eye = vec3 (sin angle * dist) (boatMid + dist * 0.3) (cos angle * dist)
            , target = vec3 0 lookY 0
            }

        ctx =
            Ocean.makeCtx cam time width height
                |> Ocean.withMap map
                |> Ocean.withCurvature 0

        state =
            { position = vec3 0 (Physics.waterElevation 0 0 time) 0
            , heading = 0
            , speed = 0
            , steer = 0
            , sailPower = 1
            , sailAngle = 25
            , heel = 0
            , pitch = 2 * sin (time * 1.7)
            , bumped = False
            , sail = 1
            , carriedStandard = Nothing
            }

        dummyDraw =
            { prop = \_ _ _ -> []
            , fitted = \_ _ _ _ -> []
            }
    in
    canvas width
        height
        ([ Ocean.skyEntity ctx, Ocean.oceanEntity ctx ]
            ++ boatEntities ctx width height dummyDraw { mesh = mesh, state = state, sailTint = Nothing, isGhost = False, anchored = False, scale = 1 }
        )


canvas : Int -> Int -> List WebGL.Entity -> Html msg
canvas =
    canvasWith True []


canvasWith : Bool -> List (Html.Attribute msg) -> Int -> Int -> List WebGL.Entity -> Html msg
canvasWith useAntialias extra width height entities =
    let
        options =
            if useAntialias then
                [ WebGL.alpha False
                , WebGL.antialias
                , WebGL.depth 1
                , WebGL.clearColor 0.62 0.86 0.95 1
                ]

            else
                [ WebGL.alpha False
                , WebGL.depth 1
                , WebGL.clearColor 0.62 0.86 0.95 1
                ]
    in
    WebGL.toHtmlWith
        options
        ([ Attr.width width
         , Attr.height height
         , Attr.class "w-full h-full block"

         -- `webgl-release.js` frees this canvas's WebGL context once Elm
         -- drops the canvas: Elm's WebGL never does, and every view
         -- (shipyard preview, sail view) draws on a canvas of its own.
         , Attr.attribute "data-webgl-release" ""
         ]
            ++ extra
        )
        entities



-- ENTITIES


white : Vec3
white =
    vec3 1 1 1


{-| Draw one brick boat: the hull and rig, the sails hoisted as far as
the boat's sail setting, and any captured faction standard hoisted banner.
-}
boatEntities : Ctx -> Int -> Int -> Draw -> RenderBoat -> List WebGL.Entity
boatEntities ctx width height draw rb =
    case rb.mesh of
        Nothing ->
            []

        Just mesh ->
            let
                s =
                    rb.state

                p =
                    Vec3.toRecord s.position

                world =
                    Mat4.makeTranslate3 p.x p.y p.z
                        |> rotY (degrees s.heading)
                        |> rotZ (degrees -s.heel)
                        |> rotX (degrees -s.pitch)

                model =
                    Mat4.mul (Mat4.scale3 rb.scale rb.scale rb.scale world) mesh.toBoat

                tint =
                    case rb.sailTint of
                        Just c ->
                            vec4 (Vec3.getX c) (Vec3.getY c) (Vec3.getZ c) 1

                        Nothing ->
                            vec4 1 1 1 0

                distance =
                    Vec3.distance ctx.eye s.position

                -- Each set of sails is lowered towards what it is attached to:
                -- up to the yard it hangs from, or down onto the deck, yard or
                -- mast foot it stands on (`ShipMesh.sailHoist`).
                sailPasses passes =
                    List.concatMap
                        (\set -> passes (Mat4.mul model (Sails.ShipMesh.sailHoist set s.sail)) set.scene)
                        mesh.sailSets

                hoistedBanner =
                    case s.carriedStandard of
                        Just faction ->
                            let
                                propName =
                                    case faction of
                                        Pirates ->
                                            "pirateStandard"

                                        BlueCoats ->
                                            "blueCoatStandard"

                                        RedCoats ->
                                            "redCoatStandard"

                                bannerModel =
                                    Mat4.mul world
                                        (Mat4.makeTranslate3 0 0.8 -1.2
                                            |> Mat4.scale3 0.6 0.6 0.6
                                        )
                            in
                            draw.fitted propName (BrickProps.fitHeight 1.8) bannerModel plain

                        Nothing ->
                            []
            in
            if rb.isGhost then
                ghostBrickPasses ctx width height distance (vec4 0.18 0.98 0.52 1) model mesh.scene
                    ++ sailPasses (ghostBrickPasses ctx width height distance (vec4 0.18 0.98 0.52 1))

            else
                brickPasses ctx width height distance tint model mesh.scene
                    ++ sailPasses (brickPasses ctx width height distance tint)
                    ++ hoistedBanner
                    ++ (if distance <= 45 then
                            anchorChainEntities ctx draw rb

                        else
                            []
                       )


{-| Brick-built anchor chain: `92338-f1.dat` (Chain 5 Links) segments hung
ring to ring from the boat's bow gunwale down into the sea whenever the boat's
anchor is dropped. The route is a catenary cubic spline (`LDraw.Flex.evaluateSpline`)
in LDU; each rigid 100 LDU segment spans one chord of it, so consecutive
segments share an end ring, and every other segment is rolled a quarter turn
so the rings interlock like real chain.
-}
anchorChainEntities : Ctx -> Draw -> RenderBoat -> List WebGL.Entity
anchorChainEntities ctx draw rb =
    if not rb.anchored || rb.isGhost then
        []

    else
        let
            s =
                rb.state

            p =
                Vec3.toRecord s.position

            world =
                Mat4.makeTranslate3 p.x p.y p.z
                    |> rotY (degrees s.heading)
                    |> rotZ (degrees -s.heel)
                    |> rotX (degrees -s.pitch)

            len =
                rb.mesh |> Maybe.map .lengthMeters |> Maybe.withDefault 5.0

            halfLen =
                0.5 * len

            -- Exact 1:1 brick scale (0.035 m/LDU) matching the boat's own bricks and studs.
            linkScale =
                Sails.ShipMesh.studScale

            -- The chain comes off the bow gunwale, on the hull.
            hawsePoint =
                Mat4.transform world (vec3 -0.35 1.5 (halfLen * 0.42))

            rad =
                degrees s.heading

            fwdX =
                sin rad

            fwdZ =
                cos rad

            sideX =
                negate (cos rad)

            sideZ =
                sin rad

            forwardOffset =
                halfLen * 0.6 + 1.6

            sideOffset =
                2.6

            anchorX =
                p.x + fwdX * forwardOffset + sideX * sideOffset

            anchorZ =
                p.z + fwdZ * forwardOffset + sideZ * sideOffset

            waterY =
                Physics.seaElevation ctx.sea anchorX anchorZ ctx.time

            -- Plunge well below the water surface so the ocean depth buffer clips the submerged chain cleanly.
            anchorPoint =
                vec3 anchorX (waterY - 2.4) anchorZ

            startTangent =
                vec3 (fwdX * 0.35 + sideX * 0.85) 0.15 (fwdZ * 0.35 + sideZ * 0.85)

            endTangent =
                vec3 (fwdX * 0.1 + sideX * 0.2) -1 (fwdZ * 0.1 + sideZ * 0.2)

            toLdu =
                Vec3.scale (1 / linkScale)

            endLdu =
                toLdu anchorPoint

            -- Dense samples of the route in LDU, walked into exact 100 LDU chords.
            route =
                Flex.evaluateSpline
                    { startPoint = toLdu hawsePoint
                    , startTangent = startTangent
                    , endPoint = endLdu
                    , endTangent = endTangent
                    , slack = 1.0
                    , segmentPitch = 4
                    }

            ringPoints =
                chainRingPoints chain5Pitch (List.map .point route.frames ++ [ endLdu ])

            chainColor =
                tint3 (BrickLook.colour 72)

            drawSegment idx ( from, to ) =
                draw.prop "92338-f1.dat"
                    (Mat4.mul (Mat4.makeScale3 linkScale linkScale linkScale)
                        (chainSegmentMatrix (toFloat (modBy 2 idx) * pi / 2) from to)
                    )
                    chainColor
        in
        List.map2 Tuple.pair ringPoints (List.drop 1 ringPoints)
            |> List.indexedMap drawSegment
            |> List.concat


{-| End ring to end ring length of `92338-f1.dat` (Chain 5 Links), in LDU.
-}
chain5Pitch : Float
chain5Pitch =
    100


{-| Walk a polyline into points exactly `pitch` apart: each next point is the
first sample at least `pitch` from the last, pulled in onto that distance. A
last point past the end keeps the chain whole down to (and below) its end.
-}
chainRingPoints : Float -> List Vec3 -> List Vec3
chainRingPoints pitch samples =
    case samples of
        [] ->
            []

        first :: rest ->
            let
                step q ( last, acc ) =
                    if Vec3.distance last q >= pitch then
                        let
                            next =
                                Vec3.add last (Vec3.scale pitch (Vec3.normalize (Vec3.sub q last)))
                        in
                        ( next, next :: acc )

                    else
                        ( last, acc )

                ( lastRing, rings ) =
                    List.foldl step ( first, [ first ] ) rest

                end =
                    List.foldl (\q _ -> q) first rest

                tail =
                    if Vec3.distance lastRing end > 1 then
                        [ Vec3.add lastRing (Vec3.scale pitch (Vec3.normalize (Vec3.sub end lastRing))) ]

                    else
                        []
            in
            List.reverse rings ++ tail


{-| Place one chain segment (in LDU) with its first end ring at `from` and its
last at `to`, rolled by `roll` about its own axis. `Game.BrickProps` bakes parts
with Y and Z flipped, so the chain runs from z = 0 to z = -100; the half turn
about Y points it along +Z, the chord's direction.
-}
chainSegmentMatrix : Float -> Vec3 -> Vec3 -> Mat4
chainSegmentMatrix roll from to =
    let
        dir =
            Vec3.normalize (Vec3.sub to from)

        side =
            if abs (Vec3.getY dir) > 0.98 then
                vec3 1 0 0

            else
                Vec3.normalize (Vec3.cross (vec3 0 1 0) dir)

        up =
            Vec3.cross dir side
    in
    Mat4.mul (Mat4.makeTranslate from) (Mat4.makeBasis side up dir)
        |> rotZ roll
        |> rotY pi


{-| Draw the phantom ghost vessel: ethereal glowing trans-green spectral tint,
semi-transparent ghost pass, glowing rim, and spectral green edges.
-}
ghostBrickPasses : Ctx -> Int -> Int -> Float -> Vec4 -> Mat4 -> Scene -> List WebGL.Entity
ghostBrickPasses ctx width height distance tint model scene =
    let
        surface =
            WebGL.entityWith [ DepthTest.default, Blend.add Blend.srcAlpha Blend.oneMinusSrcAlpha ]
                ghostVertexShader
                foggedBrickFragmentShader
                scene.triangleMesh
                { modelMatrix = model
                , viewMatrix = ctx.view
                , projectionMatrix = ctx.perspective
                , viewPosition = ctx.eye
                , lightDirection = Ocean.sunDirection
                , instanceColor = tint
                , ambientStrength = 0.85
                , lightStrength = 0.55
                , specularStrength = 0.3
                , specularPower = 16
                , rimStrength = 0.85
                , rimPower = 1.8
                , vibrance = 0.4
                , metallic = 0
                , u_ghostMode = 1.0
                , u_ghostAlpha = 0.75
                , u_fogColor = Ocean.horizonColour ctx
                , u_fogNear = Ocean.fogNear ctx
                , u_fogFar = Ocean.fogFar ctx
                , u_curvature = ctx.curvature
                }

        edgeWidth =
            if not (Quality.settings ctx.quality).edgeShader then
                0

            else
                clamp 0 1.2 (1.2 * (26 - distance) / 10)

        edges =
            if edgeWidth > 0.3 then
                [ WebGL.entityWith
                    [ DepthTest.lessOrEqual { write = False, near = 0, far = 1 }
                    , Blend.add Blend.srcAlpha Blend.oneMinusSrcAlpha
                    ]
                    curvedEdgeVertexShader
                    curvedEdgeFragmentShader
                    scene.lineMesh
                    { modelMatrix = model
                    , viewMatrix = ctx.view
                    , projectionMatrix = ctx.perspective
                    , viewPosition = ctx.eye
                    , u_curvature = ctx.curvature
                    , edgeColor = vec3 0.18 0.98 0.52
                    , viewportWidth = toFloat width
                    , viewportHeight = toFloat height
                    , lineWidth = edgeWidth
                    }
                ]

            else
                []
    in
    surface :: edges


{-| Ghost vessel vertex shader: tints all hull and sail bricks with the ethereal
spectral green tint.
-}
ghostVertexShader : WebGL.Shader Vertex FoggedBrickUniforms { vColor : Vec4, vNormalWorld : Vec3, vPositionWorld : Vec3 }
ghostVertexShader =
    [glsl|
        attribute vec3 position;
        attribute vec3 normal;
        attribute vec4 color;
        attribute float inherit;

        uniform mat4 modelMatrix;
        uniform mat4 viewMatrix;
        uniform mat4 projectionMatrix;
        uniform mediump vec3 viewPosition;
        uniform float u_curvature;
        uniform vec4 instanceColor;

        varying vec4 vColor;
        varying vec3 vNormalWorld;
        varying vec3 vPositionWorld;

        void main() {
            vec4 worldPosition = modelMatrix * vec4(position, 1.0);
            vec2 d = worldPosition.xz - viewPosition.xz;
            worldPosition.y += dot(d, d) * u_curvature;
            gl_Position = projectionMatrix * viewMatrix * worldPosition;
            vColor = vec4(mix(color.rgb, instanceColor.rgb, 0.8), 0.75);
            vNormalWorld = mat3(modelMatrix) * normal;
            vPositionWorld = worldPosition.xyz;
        }
    |]


curveModelMat : Ctx -> Mat4 -> Mat4
curveModelMat ctx model =
    if ctx.curvature == 0 then
        model

    else
        let
            pos =
                Mat4.transform model (vec3 0 0 0)

            dx =
                Vec3.getX pos - Vec3.getX ctx.eye

            dz =
                Vec3.getZ pos - Vec3.getZ ctx.eye
        in
        Mat4.mul (Mat4.makeTranslate3 0 ((dx * dx + dz * dz) * ctx.curvature) 0) model


{-| Draw one brick scene: the plastic surface pass, then the brick edges
while it is near enough for them to read as edges rather than a dark smear.
Storm gloom dims the light and lightning flashes it.
-}
brickPasses : Ctx -> Int -> Int -> Float -> Vec4 -> Mat4 -> Scene -> List WebGL.Entity
brickPasses ctx width height distance tint model scene =
    let
        surface =
            WebGL.entityWith (BrickProps.surfaceSettings scene.bfcCertified model)
                brickVertexShader
                foggedBrickFragmentShader
                scene.triangleMesh
                { modelMatrix = model
                , viewMatrix = ctx.view
                , projectionMatrix = ctx.perspective
                , viewPosition = ctx.eye
                , lightDirection = Ocean.sunDirection
                , instanceColor = tint
                , ambientStrength = 0.62 - 0.22 * ctx.gloom + 0.5 * ctx.flash
                , lightStrength = 0.5 * (1 - 0.6 * ctx.gloom)
                , specularStrength = 0.18 * (1 - ctx.gloom)
                , specularPower = 24
                , rimStrength = 0.1
                , rimPower = 2.5
                , vibrance = 0.2
                , metallic = 0
                , u_ghostMode = 0
                , u_ghostAlpha = 1
                , u_fogColor = Ocean.horizonColour ctx
                , u_fogNear = Ocean.fogNear ctx
                , u_fogFar = Ocean.fogFar ctx
                , u_curvature = ctx.curvature
                }

        edgeWidth =
            if not (Quality.settings ctx.quality).edgeShader then
                0

            else
                clamp 0 1.2 (1.2 * (26 - distance) / 10)

        edges =
            if edgeWidth > 0.3 then
                [ WebGL.entityWith
                    [ DepthTest.lessOrEqual { write = False, near = 0, far = 1 }
                    , Blend.add Blend.srcAlpha Blend.oneMinusSrcAlpha
                    ]
                    curvedEdgeVertexShader
                    curvedEdgeFragmentShader
                    scene.lineMesh
                    { modelMatrix = model
                    , viewMatrix = ctx.view
                    , projectionMatrix = ctx.perspective
                    , viewPosition = ctx.eye
                    , u_curvature = ctx.curvature
                    , edgeColor = vec3 0.12 0.13 0.16
                    , viewportWidth = toFloat width
                    , viewportHeight = toFloat height
                    , lineWidth = edgeWidth
                    }
                ]

            else
                []
    in
    surface :: edges


{-| The brick pipeline's vertex shader, with one change: vertices flagged in
`inherit` (the sail bricks, see `Sails.ShipMesh`) take `instanceColor` when
its alpha is 1, which paints another player's sails in their colour. With
alpha 0 every brick keeps its own colour.
-}
brickVertexShader : WebGL.Shader Vertex FoggedBrickUniforms { vColor : Vec4, vNormalWorld : Vec3, vPositionWorld : Vec3 }
brickVertexShader =
    [glsl|
        attribute vec3 position;
        attribute vec3 normal;
        attribute vec4 color;
        attribute float inherit;

        uniform mat4 modelMatrix;
        uniform mat4 viewMatrix;
        uniform mat4 projectionMatrix;
        uniform mediump vec3 viewPosition;
        uniform float u_curvature;
        uniform vec4 instanceColor;

        varying vec4 vColor;
        varying vec3 vNormalWorld;
        varying vec3 vPositionWorld;

        void main() {
            vec4 worldPosition = modelMatrix * vec4(position, 1.0);
            vec2 d = worldPosition.xz - viewPosition.xz;
            worldPosition.y += dot(d, d) * u_curvature;
            gl_Position = projectionMatrix * viewMatrix * worldPosition;
            vColor = mix(color, vec4(instanceColor.rgb, color.a), inherit * instanceColor.a);
            vNormalWorld = mat3(modelMatrix) * normal;
            vPositionWorld = worldPosition.xyz;
        }
    |]


type alias CurvedEdgeUniforms =
    { modelMatrix : Mat4
    , viewMatrix : Mat4
    , projectionMatrix : Mat4
    , viewPosition : Vec3
    , u_curvature : Float
    , edgeColor : Vec3
    , viewportWidth : Float
    , viewportHeight : Float
    , lineWidth : Float
    }


curvedEdgeVertexShader : WebGL.Shader EdgeShader.EdgeVertex CurvedEdgeUniforms { vSide : Float }
curvedEdgeVertexShader =
    [glsl|
        attribute vec3 position;
        attribute vec3 other;
        attribute float side;

        uniform mat4 modelMatrix;
        uniform mat4 viewMatrix;
        uniform mat4 projectionMatrix;
        uniform vec3 viewPosition;
        uniform float u_curvature;
        uniform float viewportWidth;
        uniform float viewportHeight;
        uniform float lineWidth;

        varying float vSide;

        void main() {
            vec4 world0 = modelMatrix * vec4(position, 1.0);
            vec2 d0 = world0.xz - viewPosition.xz;
            world0.y += dot(d0, d0) * u_curvature;

            vec4 world1 = modelMatrix * vec4(other, 1.0);
            vec2 d1 = world1.xz - viewPosition.xz;
            world1.y += dot(d1, d1) * u_curvature;

            vec4 clip0 = projectionMatrix * viewMatrix * world0;
            vec4 clip1 = projectionMatrix * viewMatrix * world1;

            vec2 dir = clip1.xy / clip1.w - clip0.xy / clip0.w;
            float len = length(dir);
            if (len > 0.0001) {
                dir = dir / len;
            } else {
                dir = vec2(1.0, 0.0);
            }

            vec2 perp = vec2(-dir.y, dir.x);
            vec2 offset = perp * (lineWidth / vec2(viewportWidth, viewportHeight)) * clip0.w;

            gl_Position = clip0 + vec4(offset * side, 0.0, 0.0);
            vSide = side;
        }
    |]


curvedEdgeFragmentShader : WebGL.Shader {} CurvedEdgeUniforms { vSide : Float }
curvedEdgeFragmentShader =
    [glsl|
        precision mediump float;
        uniform vec3 edgeColor;

        varying float vSide;

        void main() {
            float alpha = 1.0 - smoothstep(0.7, 1.0, abs(vSide));
            gl_FragColor = vec4(clamp(edgeColor, 0.0, 1.0), alpha);
        }
    |]


type alias FoggedBrickUniforms =
    { modelMatrix : Mat4
    , viewMatrix : Mat4
    , projectionMatrix : Mat4
    , viewPosition : Vec3
    , lightDirection : Vec3
    , instanceColor : Vec4
    , ambientStrength : Float
    , lightStrength : Float
    , specularStrength : Float
    , specularPower : Float
    , rimStrength : Float
    , rimPower : Float
    , vibrance : Float
    , metallic : Float
    , u_ghostMode : Float
    , u_ghostAlpha : Float
    , u_fogColor : Vec3
    , u_fogNear : Float
    , u_fogFar : Float
    , u_curvature : Float
    }


{-| Plastic fragment shader with horizon fog matching `Sails.OceanShader`.
-}
foggedBrickFragmentShader : WebGL.Shader {} FoggedBrickUniforms { vColor : Vec4, vNormalWorld : Vec3, vPositionWorld : Vec3 }
foggedBrickFragmentShader =
    [glsl|
        precision mediump float;

        uniform vec3 lightDirection;
        uniform vec3 viewPosition;
        uniform float ambientStrength;
        uniform float lightStrength;
        uniform float specularStrength;
        uniform float specularPower;
        uniform float rimStrength;
        uniform float rimPower;
        uniform float vibrance;
        uniform float metallic;
        uniform float u_ghostMode;
        uniform float u_ghostAlpha;
        uniform vec3 u_fogColor;
        uniform float u_fogNear;
        uniform float u_fogFar;

        varying vec4 vColor;
        varying vec3 vNormalWorld;
        varying vec3 vPositionWorld;

        void main() {
            float dist = length(viewPosition - vPositionWorld);
            float fog = smoothstep(u_fogNear, u_fogFar, dist);
            if (fog >= 0.999) {
                if (u_ghostMode > 0.5) {
                    gl_FragColor = vec4(u_fogColor, 0.0);
                } else {
                    gl_FragColor = vec4(u_fogColor, vColor.a);
                }
                return;
            }

            vec3 norm = normalize(vNormalWorld);

            vec3 lightDir = normalize(lightDirection);
            vec3 viewDir = normalize(viewPosition - vPositionWorld);

            // Physical hemisphere lighting: cool sky from above, warm bounce from ground
            float hemi = norm.y * 0.5 + 0.5;
            vec3 skyAmb = vec3(0.95, 0.98, 1.05) * ambientStrength;
            vec3 gndBounce = vec3(1.05, 0.96, 0.88) * (ambientStrength * 0.7);
            vec3 ambColor = mix(gndBounce, skyAmb, hemi);

            // Soft wrap diffuse around rounded plastic contours & cylindrical studs
            float wrap = 0.12;
            float rawDiff = dot(norm, lightDir);
            float diffuse = max(0.0, (rawDiff + wrap) / (1.0 + wrap));
            vec3 sunColor = vec3(1.02, 0.99, 0.95);
            vec3 lightColor = ambColor + sunColor * (lightStrength * diffuse);

            float specular = 0.0;
            vec3 specTint = vec3(1.0);
            if (specularStrength > 0.0001) {
                vec3 halfDir = normalize(lightDir + viewDir);
                float NdotH = max(dot(norm, halfDir), 0.0);
                float VdotH = max(dot(viewDir, halfDir), 0.0);
                float omv = 1.0 - VdotH;
                float omv2 = omv * omv;
                float omv5 = omv2 * omv2 * omv;
                float fresnel = mix(0.04 + 0.96 * omv5, 1.0, metallic * 0.6);
                // Dual-lobe specular: sharp core highlight + soft glossy shoulder
                float s2 = NdotH * NdotH;
                float s4 = s2 * s2;
                float s8 = s4 * s4;
                float s16 = s8 * s8;
                float s32 = s16 * s16;
                float sharpSpec = s32 * 0.75;
                float broadSpec = s4 * 0.25;
                float specBoost = 1.0 + metallic * 1.4;
                specular = (sharpSpec + broadSpec) * specularStrength * fresnel * specBoost;
                specTint = mix(vec3(1.0), vColor.rgb, metallic * 0.85);
            }

            float oneMinusNV = 1.0 - max(dot(norm, viewDir), 0.0);

            // Metallic studio reflection from sky/horizon
            vec3 metalReflect = vec3(0.0);
            if (metallic > 0.01) {
                vec3 refVec = reflect(-viewDir, norm);
                float horizonRef = smoothstep(-0.2, 0.4, refVec.y);
                vec3 reflSky = mix(vec3(0.35, 0.38, 0.45), vec3(0.95, 0.98, 1.10), horizonRef);
                float specFacing = oneMinusNV * oneMinusNV * oneMinusNV;
                metalReflect = vColor.rgb * reflSky * (metallic * (0.35 + 0.45 * specFacing));
            }

            float rim = 0.0;
            if (rimStrength > 0.0001) {
                float facingLight = max(0.08, dot(norm, lightDir));
                rim = oneMinusNV * oneMinusNV * rimStrength * facingLight;
            }

            vec3 baseDiffuse = vColor.rgb * lightColor * (1.0 - specular * (0.6 + metallic * 0.4));
            vec3 litColor = baseDiffuse + specTint * specular + vec3(rim) + metalReflect;
            if (abs(vibrance) > 0.0001) {
                float luma = dot(litColor, vec3(0.2126, 0.7152, 0.0722));
                litColor = mix(vec3(luma), litColor, 1.0 + clamp(vibrance, -0.5, 0.5));
            }

            if (u_ghostMode > 0.5) {
                float gray = dot(litColor, vec3(0.299, 0.587, 0.114));
                litColor = mix(litColor, vec3(gray), 0.75);
                gl_FragColor = vec4(mix(clamp(litColor, 0.0, 1.0), u_fogColor, fog), u_ghostAlpha * (1.0 - fog));
            } else {
                gl_FragColor = vec4(mix(clamp(litColor, 0.0, 1.0), u_fogColor, fog), vColor.a);
            }
        }
    |]


ocean : Ctx -> Mat4 -> Vec3 -> WebGL.Mesh PropVertex -> WebGL.Entity
ocean =
    Ocean.propEntity


{-| How to draw a brick prop: `prop` with a full model matrix, `fitted` with
a placement and a fit (see `Game.BrickProps.fitHeight` and friends), each
with a tint for the prop's colour-16 parts.
-}
type alias Draw =
    { prop : String -> Mat4 -> Vec4 -> List WebGL.Entity
    , fitted : String -> (PropModel -> Mat4) -> Mat4 -> Vec4 -> List WebGL.Entity
    }


{-| Brick edge lines only on props near the camera.
-}
edgeWidthAt : Ctx -> Vec3 -> Float
edgeWidthAt ctx at =
    if not (Quality.settings ctx.quality).edgeShader then
        0

    else
        clamp 0 1.2 (1.2 * (30 - Vec3.distance ctx.eye at) / 10)


plain : Vec4
plain =
    vec4 1 1 1 1


tint3 : Vec3 -> Vec4
tint3 c =
    vec4 (Vec3.getX c) (Vec3.getY c) (Vec3.getZ c) 1


{-| A harbour: a pier from the shore of the island it docks on out towards
the harbour, with a pirate flag where it leaves the beach, and a grey ring
round the ones already visited. A harbour's pier is solid and can be smashed
(`Sails.Harbours`): a smashed pier is not drawn, its bricks fly off as debris
instead.
-}
harbourEntities : (Vec3 -> Float -> Bool) -> Ctx -> Int -> Int -> (String -> Maybe ShipMesh) -> Draw -> IslandMesh.CourseMesh -> List Int -> Harbours.Damage -> Course -> Waypoint -> List WebGL.Entity
harbourEntities inView ctx width height scenery draw islandMeshes harboursVisited damage course wp =
    let
        p =
            Vec3.toRecord wp.position
    in
    if not (inView (vec3 p.x 4 p.z) (wp.radius + 25)) then
        []

    else
        let
            visited =
                List.member wp.index harboursVisited

            ring =
                if visited && inView (vec3 p.x 2.0 p.z) (wp.radius * 1.1 + 4.0) then
                    [ ocean ctx (Mat4.makeTranslate3 p.x 0.35 p.z |> Mat4.scale3 wp.radius 1 wp.radius) (vec3 0.55 0.58 0.62) ringMesh ]

                else
                    []

            -- The pier runs from the beach of the island the harbour docks on
            -- (the one with the nearest shore) out towards the harbour, like a
            -- town's pier, with a pirate flag where it leaves the beach.
            pier =
                case Harbours.dockIsland course.islands p of
                    Just isl ->
                        let
                            bearing =
                                180 / pi * atan2 (p.x - isl.x) (p.z - isl.z)

                            pierSpot =
                                IslandMesh.pierFor islandMeshes isl bearing

                            flagPos =
                                vec3 pierSpot.shoreX (max 0.48 pierSpot.shoreY) pierSpot.shoreZ

                            flagProp =
                                course.towns
                                    |> List.filter (\t -> t.island == isl)
                                    |> List.filterMap .faction
                                    |> List.head
                                    |> Maybe.map
                                        (\faction ->
                                            case faction of
                                                Pirates ->
                                                    "pirateStandard"

                                                BlueCoats ->
                                                    "blueCoatStandard"

                                                RedCoats ->
                                                    "redCoatStandard"
                                        )
                                    |> Maybe.withDefault "pirateFlag"

                            flagEntities =
                                if inView (Vec3.add flagPos (vec3 0 1.6 0)) 2.5 then
                                    draw.fitted flagProp
                                        (BrickProps.fitHeight 3.2)
                                        (Mat4.makeTranslate flagPos |> rotY (degrees pierSpot.bearing))
                                        plain

                                else
                                    []
                        in
                        -- A smashed pier is gone (its bricks are debris).
                        (if Harbours.isWrecked damage wp.index then
                            []

                         else
                            pierInView inView ctx width height scenery pierSpot
                        )
                            ++ flagEntities

                    Nothing ->
                        []
        in
        pier ++ ring


{-| Islands generated procedurally as stepped 4-tier brick shells
(`Sails.IslandMesh`) sized to each island's radius and height in the map's
colours (`Sails.World.islandPalette`), dressed once per voyage
(`Sails.IslandDressing`): groves of the biome's trees, the towns' houses and
halls along their paths, rocks, a farm, undergrowth and the hub's fort,
lighthouse or cairn.

An island near the camera (its shore within `nearDressing`) is drawn in real
catalog bricks, one prop per item at the islands' one brick scale, each culled
against the view; its small props (bushes, flowers, lamps) only within
`Sails.IslandDressing.smallPropRange`, and brick edges only on props close
by. An island farther off is a single draw call: its shell with the far
proxies of its dressing baked in (`IslandMesh.IslandMeshes.far`), plus the
hub's landmark in real bricks, which is seen from across the course. Until
an island's props have loaded it shows the far mesh. Once a building of the
island has fallen, the far look is its split (`IslandMesh.farMeshes`): the
base and one small draw per standing building.

-}
islandEntities :
    (Vec3 -> Float -> Bool)
    -> Ctx
    -> BrickProps.View
    -> Draw
    -> Props
    -> Course
    -> IslandMesh.CourseMesh
    -> List WebGL.Entity
islandEntities inView ctx pv draw props _ islandMeshes =
    let
        qualitySettings =
            Quality.settings ctx.quality

        nearDressingDist =
            qualitySettings.nearDressingDist

        studRangeDist =
            qualitySettings.studRange

        smallPropDist =
            smallPropRangeFor ctx

        shoreDistanceOf isl =
            max 0 (Vec3.distance ctx.eye (vec3 isl.x 0 isl.z) - isl.radius)

        isVisible isl =
            inView (vec3 isl.x (0.45 * isl.height) isl.z) (1.1 * isl.radius + 0.6 * isl.height + 12)
    in
    List.concatMap
        (\entry ->
            let
                isl =
                    entry.island
            in
            if not (isVisible isl) then
                []

            else
                let
                    shoreDist =
                        shoreDistanceOf isl

                    near =
                        shoreDist < nearDressingDist && List.all (\name -> Dict.member name props) entry.propNames

                    -- Placements are worked out once per voyage
                    -- (`IslandMesh.Placed`); only the culling runs per frame.
                    drawItem placed =
                        if placed.item.small && Vec3.distance ctx.eye placed.centre > smallPropDist then
                            []

                        else if inView placed.centre placed.radius then
                            case placed.customProp of
                                Just custom ->
                                    let
                                        liftedModel =
                                            Mat4.mul placed.model (Mat4.makeTranslate3 0 -(Vec3.getY custom.boundsMin) 0)
                                    in
                                    BrickProps.draw pv (curveModelMat ctx liftedModel) placed.tint (edgeWidthAt ctx (Mat4.transform liftedModel (vec3 0 0 0))) custom

                                Nothing ->
                                    draw.prop placed.item.prop placed.model placed.tint

                        else
                            []
                in
                if near then
                    let
                        shellEntities =
                            case entry.bareShell of
                                Just shell ->
                                    [ Ocean.islandEntity ctx isl shell ]

                                Nothing ->
                                    []

                        studEntities =
                            case ( studRangeDist > 0 && shoreDist < studRangeDist, entry.studs ) of
                                ( True, Just studMesh ) ->
                                    [ Ocean.islandEntity ctx isl studMesh ]

                                _ ->
                                    []

                        dressingEntities =
                            List.concatMap drawItem entry.placed

                        plotRings =
                            entry.placed
                                |> List.filterMap
                                    (\p ->
                                        if IslandDressing.isPlotMarker p.item.prop && p.customProp == Nothing && inView p.centre (max p.radius 3.2) then
                                            let
                                                -- 2.85 m round a 6 x 6 pad (reach 2.1 m), as much
                                                -- wider than a smaller pad.
                                                ring =
                                                    2.85 * p.item.reach / 2.1
                                            in
                                            Just (ocean ctx (Mat4.makeTranslate3 p.item.spot.x (p.item.spot.y + 0.08) p.item.spot.z |> Mat4.scale3 ring 1 ring) (vec3 0.18 0.88 0.52) ringMesh)

                                        else
                                            Nothing
                                    )
                    in
                    shellEntities
                        ++ studEntities
                        ++ dressingEntities
                        ++ plotRings

                else
                    List.map (Ocean.islandEntity ctx isl) (IslandMesh.farMeshes entry) ++ List.concatMap drawItem entry.landmarks
        )
        islandMeshes


{-| The hub island of a course, where the landmark, its beam and the
seabirds are.
-}
hubOf : Course -> Maybe Island
hubOf course =
    course.islands
        |> List.filter (\isl -> isl.role == Hub)
        |> List.head


{-| Where the hub's landmark stands, on its hill (snapped to the summit stud).
-}
landmarkPos : Island -> HubLandmark -> Vec3
landmarkPos isl kind =
    let
        spot =
            IslandDressing.landmarkSpot isl kind
    in
    vec3 spot.x spot.y spot.z


cachedLandmarkPos : Island -> HubLandmark -> IslandMesh.CourseMesh -> Vec3
cachedLandmarkPos isl kind islandMeshes =
    let
        fromMeshes =
            islandMeshes
                |> List.filter (\entry -> entry.island.role == Hub)
                |> List.head
                |> Maybe.andThen (\entry -> List.head entry.landmarks)
                |> Maybe.map (\p -> vec3 p.item.spot.x p.item.spot.y p.item.spot.z)
    in
    case fromMeshes of
        Just pos ->
            pos

        Nothing ->
            landmarkPos isl kind


{-| The sweeping light from the fort's watchtower or the lighthouse on the
hub island (a cairn has none).
-}
lighthouseBeamEntity : Ctx -> Float -> Course -> IslandMesh.CourseMesh -> List WebGL.Entity
lighthouseBeamEntity ctx time course islandMeshes =
    case ( hubOf course, (World.dressing course.map).landmark ) of
        ( Just _, Cairn ) ->
            []

        ( Just isl, landmark ) ->
            let
                model =
                    Mat4.makeTranslate (Vec3.add (cachedLandmarkPos isl landmark islandMeshes) (vec3 0 (beamHeight landmark) 0))
                        |> rotY (time * 0.75)
            in
            [ ocean ctx model (vec3 1.0 0.72 0.32) lighthouseBeamMesh ]

        ( Nothing, _ ) ->
            []


{-| Height of the landmark's light above its foot, in metres at the real
brick scale: the fort's torch or the lighthouse lamp.
-}
beamHeight : HubLandmark -> Float
beamHeight landmark =
    case landmark of
        Fort ->
            212 * Scenery.metersPerLdu

        Lighthouse ->
            IslandDecor.lighthouseLamp

        Cairn ->
            0


{-| Decoration out on the water, clear of the route and the islands
(`Course.decor`): coral reefs, a wreck run aground and rock sea arches.
Only the reefs are in the physics (deep keels ground on them, see
`Physics.checkReefGrounding`); the boats sail through the rest as if they
were not there.
-}
decorEntities : (Vec3 -> Float -> Bool) -> Ctx -> Int -> Int -> (String -> Maybe ShipMesh) -> Draw -> Course -> List WebGL.Entity
decorEntities inView ctx width height scenery draw course =
    List.concatMap
        (\d ->
            case d.kind of
                Reef ->
                    if inView (vec3 d.x 0.0 d.z) 3.5 then
                        draw.fitted "reef" (BrickProps.fitHeight 1.8) (Mat4.makeTranslate3 d.x -0.9 d.z |> rotY d.yaw) plain

                    else
                        []

                Wreck ->
                    if inView (vec3 d.x 1.2 d.z) 5.0 then
                        draw.fitted "wreck" (BrickProps.fitHeight 4.5) (Mat4.makeTranslate3 d.x -1.1 d.z |> rotY d.yaw) plain

                    else
                        []

                SeaArch ->
                    if inView (vec3 d.x 2.1 d.z) 6.0 then
                        sceneryEntities ctx width height scenery Scenery.seaArch (vec3 d.x -1.0 d.z) (d.yaw * 180 / pi)

                    else
                        []
        )
        course.decor


{-| A flock of tiny brick gulls wheeling on thermal updrafts high above the hub island.
-}
seabirdFlockEntities : (Vec3 -> Float -> Bool) -> Draw -> Float -> Course -> List WebGL.Entity
seabirdFlockEntities inView draw time course =
    case hubOf course of
        Just isl ->
            let
                centerX =
                    isl.x + 0.2 * isl.radius

                centerZ =
                    isl.z + 0.1 * isl.radius

                baseY =
                    isl.height + 14.0
            in
            if not (inView (vec3 centerX baseY centerZ) 24.0) then
                []

            else
                let
                    bird i =
                        let
                            phase =
                                toFloat i * (2.0 * pi / 5.0)

                            orbitRadius =
                                18.0 + 3.0 * sin (toFloat i * 1.7)

                            ang =
                                time * 0.45 + phase

                            x =
                                centerX + orbitRadius * cos ang

                            z =
                                centerZ + orbitRadius * sin ang

                            y =
                                baseY + 2.0 * sin (time * 1.2 + toFloat i)

                            yaw =
                                -ang + (pi / 2.0)

                            model =
                                Mat4.makeTranslate3 x y z
                                    |> rotY yaw
                        in
                        if inView (vec3 x y z) 1.5 then
                            draw.fitted "seabird"
                                (BrickProps.fitBox { width = 1.2, height = 0.4, depth = 0.8 })
                                model
                                plain

                        else
                            []
                in
                List.concatMap bird (List.range 0 4)

        Nothing ->
            []


{-| A brick scenery piece standing at a point, its front facing `bearing`.
Nothing is drawn until its parts are in.
-}
sceneryEntities : Ctx -> Int -> Int -> (String -> Maybe ShipMesh) -> Scenery.Piece -> Vec3 -> Float -> List WebGL.Entity
sceneryEntities ctx width height scenery piece at bearing =
    case scenery (Scenery.key piece) of
        Just mesh ->
            let
                p =
                    Vec3.toRecord at

                model =
                    Mat4.makeTranslate3 p.x p.y p.z
                        |> rotY (degrees bearing)
                        |> (\m -> Mat4.mul m mesh.toBoat)
            in
            brickPasses ctx width height (Vec3.distance ctx.eye at) (vec4 1 1 1 0) model mesh.scene

        Nothing ->
            []


{-| Render a shore pier if its bounding sphere is inside the view frustum and
visibility range. Shared by `townEntities` and `harbourEntities`.
-}
pierInView : (Vec3 -> Float -> Bool) -> Ctx -> Int -> Int -> (String -> Maybe ShipMesh) -> IslandGrid.PierPlacement -> List WebGL.Entity
pierInView inView ctx width height scenery pier =
    let
        pierPos =
            vec3 pier.x pier.y pier.z

        rad =
            degrees pier.bearing

        center =
            Vec3.add pierPos (vec3 (5.6 * sin rad) 1.5 (5.6 * cos rad))
    in
    if inView center 8.0 then
        sceneryEntities ctx width height scenery Scenery.pier pierPos pier.bearing

    else
        []


{-| Each town: its pier from the beach out to the water's edge (unless it
has been shot down, `piersDown` by town index, see `Sails.Structures`), and
the faction standard at the end of the pier on the island shore (drawn only
if still safe at the citadel). The town's houses are part of the island's
dressing (`islandEntities`).
-}
townEntities : (Vec3 -> Float -> Bool) -> Ctx -> Int -> Int -> (String -> Maybe ShipMesh) -> Draw -> IslandMesh.CourseMesh -> List StandardState -> List Int -> List Town -> List WebGL.Entity
townEntities inView ctx width height scenery draw islandMeshes standards piersDown towns =
    List.indexedMap
        (\townIndex town ->
            let
                isl =
                    town.island

                pier =
                    IslandMesh.pierFor islandMeshes isl town.bearing

                standardProp =
                    case town.faction of
                        Just f ->
                            if List.any (isAtCitadel f) standards then
                                case f of
                                    Pirates ->
                                        Just "pirateStandard"

                                    BlueCoats ->
                                        Just "blueCoatStandard"

                                    RedCoats ->
                                        Just "redCoatStandard"

                            else
                                Nothing

                        Nothing ->
                            Nothing

                standardEntities =
                    case standardProp of
                        Just prop ->
                            let
                                stdY =
                                    pier.shoreY
                            in
                            if inView (vec3 pier.shoreX (stdY + 1.6) pier.shoreZ) 2.5 then
                                draw.fitted prop
                                    (BrickProps.fitHeight 3.2)
                                    (Mat4.makeTranslate3 pier.shoreX stdY pier.shoreZ |> rotY (degrees pier.bearing))
                                    plain

                            else
                                []

                        Nothing ->
                            []
            in
            (if List.member townIndex piersDown then
                []

             else
                pierInView inView ctx width height scenery pier
            )
                ++ standardEntities
        )
        towns
        |> List.concat


{-| The rubble of a building shot down (`Sails.Structures.rubble`): a low
heap of grey rock bricks where it stood, one prop.
-}
rubbleEntities : (Vec3 -> Float -> Bool) -> Draw -> Structures.Rubble -> List WebGL.Entity
rubbleEntities inView draw heap =
    if inView heap.at heap.size then
        draw.fitted "rock"
            (BrickProps.fitBox { width = heap.size, height = 0.35 * heap.size, depth = heap.size })
            (Mat4.makeTranslate heap.at |> rotY (degrees heap.bearing))
            plain

    else
        []


{-| A faction standard lost at sea: bobbing in the waves with a golden beacon glow ring.
-}
standardAtSeaEntities : Ctx -> Draw -> Float -> StandardState -> List WebGL.Entity
standardAtSeaEntities ctx draw time std =
    case std of
        AtSea faction pos age ->
            let
                p =
                    Vec3.toRecord pos

                bob =
                    Physics.seaElevation ctx.sea p.x p.z time + 0.3 * sin (age * 3.5)

                pulse =
                    4.5 * (1 + 0.08 * sin (age * 5))

                ring =
                    ocean ctx (Mat4.makeTranslate3 p.x 0.35 p.z |> Mat4.scale3 pulse 1 pulse) (vec3 1 0.84 0.15) ringMesh

                propName =
                    case faction of
                        Pirates ->
                            "pirateStandard"

                        BlueCoats ->
                            "blueCoatStandard"

                        RedCoats ->
                            "redCoatStandard"

                propMatrix =
                    Mat4.makeTranslate3 p.x (bob + 1.2) p.z
                        |> rotY (age * 1.8)
                        |> rotX (degrees (6 * sin (age * 2.5)))
                        |> rotZ (degrees (5 * cos (age * 2.0)))
            in
            ring :: draw.fitted propName (BrickProps.fitHeight 2.4) propMatrix plain

        _ ->
            []


{-| The land party's crew hats, one LDraw colour per member: red, black and
green (`crewFigure`).
-}
crewHats : List Int
crewHats =
    [ 4, 0, 2 ]


{-| LDraw colour of every crew member's body: blue.
-}
crewBody : Int
crewBody =
    1


{-| The prop name of the crew member `i` (0 to 2) of the land party.
-}
crewProp : Int -> String
crewProp i =
    "dec:crew-" ++ String.fromInt i


{-| A land party microfigure as LDraw text, standing on LDraw y = 0 at
x = z = 10 (a 1 x 1 stack on the stud lattice, `crewCentre`): a
1 x 1 brick body (3005) in `crewBody`, a yellow 1 x 1 round brick head
(3062b) and a 1 x 1 cone hat (4589) in the member's colour from `crewHats`
(`i` from 0).
-}
crewFigure : Int -> String
crewFigure i =
    let
        hat =
            List.drop i crewHats |> List.head |> Maybe.withDefault 4

        line colour y file =
            "1 " ++ String.fromInt colour ++ " 10 " ++ String.fromInt y ++ " 10 1 0 0 0 1 0 0 0 1 " ++ file
    in
    String.join "\n"
        [ "0 FILE dec-crew-" ++ String.fromInt i ++ ".ldr"
        , "0 Name: Brick Sails land party crew " ++ String.fromInt i
        , "0 Author: Brick Sails"
        , "0 BFC CERTIFY CCW"
        , line crewBody -24 "3005.dat"
        , line 14 -48 "3062b.dat"
        , line hat -72 "4589.dat"
        ]


{-| Where a crew figure's stack stands in its own LDraw X and Z: half a
stud off the origin, on the stud lattice of a 1 x 1 part.
-}
crewCentre : Float
crewCentre =
    10


{-| The draw transform of one land party figure standing at world `x y z`
facing `heading` (radians): the islands' one brick scale
(`Scenery.metersPerLdu`) and a shift that brings the figure's stack centre
onto that point.

The `dec:*` props are built with `flipYZ = True` (`propDetailOptions`), which
negates LDraw Y and Z, so the stack centre at LDraw (`crewCentre`, y,
`crewCentre`) sits at mesh (`crewCentre`, -y, -`crewCentre`). The shift is
therefore -`crewCentre` in X but +`crewCentre` in Z.

-}
crewPlacement : Float -> Float -> Float -> Float -> Mat4
crewPlacement x y z heading =
    let
        s =
            Scenery.metersPerLdu
    in
    Mat4.makeTranslate3 x y z
        |> rotY heading
        |> Mat4.scale3 s s s
        |> Mat4.translate3 -crewCentre 0 crewCentre


{-| Metres between the land party's figures, side by side.
-}
crewSpacing : Float
crewSpacing =
    0.9


{-| The land party ashore: its three microfigures side by side across its
heading at its position, each at the islands' one brick scale
(`Scenery.metersPerLdu`) on the island's ground (`IslandMesh.groundHeight`
at the figure's distance from the island's centre). Nothing while aboard.
-}
landPartyEntities : (Vec3 -> Float -> Bool) -> Draw -> Course -> LandParty.Party -> List WebGL.Entity
landPartyEntities inView draw course party =
    case party of
        LandParty.Aboard ->
            []

        LandParty.Ashore shore ->
            case List.head (List.drop shore.island course.islands) of
                Just isl ->
                    let
                        p =
                            Vec3.toRecord shore.position

                        rad =
                            degrees shore.heading

                        figure i _ =
                            let
                                off =
                                    toFloat (i - 1) * crewSpacing

                                x =
                                    p.x + off * sin rad

                                z =
                                    p.z + off * cos rad

                                y =
                                    IslandMesh.groundHeight isl x z
                            in
                            if inView (vec3 x (y + 1.3) z) 1.5 then
                                draw.prop (crewProp i)
                                    (crewPlacement x y z rad)
                                    plain

                            else
                                []
                    in
                    List.concat (List.indexedMap figure crewHats)

                Nothing ->
                    []


{-| The prop name of the pirate `i` (0 to `LandParty.bandSize` - 1) of
the band after the land party.
-}
bandProp : Int -> String
bandProp i =
    "dec:pirate-" ++ String.fromInt i


{-| LDraw colours of a band pirate: a red body and a black hat.
-}
bandBody : Int
bandBody =
    4


bandHat : Int
bandHat =
    0


{-| A band pirate microfigure as LDraw text, built as a crew figure
(`crewFigure`: body 3005, yellow head 3062b, cone hat 4589 on a 1 x 1 stack
at x = z = `crewCentre`), in `bandBody` red with a `bandHat` black hat.
-}
bandFigure : Int -> String
bandFigure i =
    let
        line colour y file =
            "1 " ++ String.fromInt colour ++ " 10 " ++ String.fromInt y ++ " 10 1 0 0 0 1 0 0 0 1 " ++ file
    in
    String.join "\n"
        [ "0 FILE dec-pirate-" ++ String.fromInt i ++ ".ldr"
        , "0 Name: Brick Sails pirate band " ++ String.fromInt i
        , "0 Author: Brick Sails"
        , "0 BFC CERTIFY CCW"
        , line bandBody -24 "3005.dat"
        , line 14 -48 "3062b.dat"
        , line bandHat -72 "4589.dat"
        ]


{-| The pirate band ashore once landed: one figure per pirate at its
position (already on the island's ground), facing the band's heading, each
drawn only when in view. Nothing before it lands or with no band.
-}
bandEntities : (Vec3 -> Float -> Bool) -> Draw -> Maybe LandParty.Band -> List WebGL.Entity
bandEntities inView draw band =
    case band of
        Just b ->
            let
                rad =
                    degrees b.heading

                figure i pos =
                    let
                        p =
                            Vec3.toRecord pos
                    in
                    if inView (vec3 p.x (p.y + 1.3) p.z) 1.5 then
                        draw.prop (bandProp i) (crewPlacement p.x p.y p.z rad) plain

                    else
                        []
            in
            List.concat (List.indexedMap figure b.pirates)

        Nothing ->
            []


{-| The prop name of a land treasure's X (`landX`).
-}
landXProp : String
landXProp =
    "dec:landX"


{-| A land treasure's map-style X as LDraw text: five red 1 x 1 tiles
(3070b) on the stud lattice in a 3-wide X (`Sails.LandParty.landXTiles`:
the centre, then one out along each diagonal), drawn at
`Sails.LandParty.landXScale`, lying on LDraw y = 0, centred on the origin,
every tile square to the lattice (no rotation, so only quarter turns).
-}
landX : String
landX =
    let
        tile ( i, j ) =
            "1 4 " ++ String.fromInt (20 * i) ++ " -8 " ++ String.fromInt (20 * j) ++ " 1 0 0 0 1 0 0 0 1 3070b.dat"
    in
    String.join "\n"
        ([ "0 FILE dec-landX.ldr"
         , "0 Name: Brick Sails land treasure X"
         , "0 Author: Brick Sails"
         , "0 BFC CERTIFY CCW"
         ]
            ++ List.map tile LandParty.landXTiles
        )


{-| A land treasure still to dig up: its X on the grass, drawn only in view
and within `Sails.IslandDressing.smallPropRange` of the camera (one prop,
nine tiles).
-}
landXEntities : (Vec3 -> Float -> Bool) -> Ctx -> Draw -> LandParty.LandTreasure -> List WebGL.Entity
landXEntities inView ctx draw t =
    if Vec3.distance ctx.eye t.position <= smallPropRangeFor ctx && inView t.position 1.5 then
        let
            p =
                Vec3.toRecord t.position
        in
        draw.prop landXProp
            (Mat4.makeTranslate3 p.x p.y p.z |> Mat4.scale3 LandParty.landXScale LandParty.landXScale LandParty.landXScale)
            plain

    else
        []


{-| Treasure still to find: the chest, and a gold ring on the water showing
how close to sail to take it aboard.
-}
treasureEntities : (Vec3 -> Float -> Bool) -> Ctx -> Int -> Int -> (String -> Maybe ShipMesh) -> Float -> List Int -> List Treasure -> List WebGL.Entity
treasureEntities inView ctx width height scenery time found treasures =
    treasures
        |> List.filter (\t -> not (List.member t.id found))
        |> List.concatMap
            (\t ->
                if inView (Vec3.add t.position (vec3 0 1.5 0)) (Physics.treasureReach + 2.0) then
                    let
                        p =
                            Vec3.toRecord t.position

                        r =
                            Physics.treasureReach * (1 + 0.05 * sin (time * 4))
                    in
                    ocean ctx (Mat4.makeTranslate3 p.x 0.4 p.z |> Mat4.scale3 r 1 r) (vec3 1 0.82 0.2) ringMesh
                        :: sceneryEntities ctx width height scenery Scenery.chest t.position t.bearing

                else
                    []
            )


{-| A flying cannonball and its trailing broadside smoke puff when in flight.
-}
ballEntity : Draw -> Cannonball -> List WebGL.Entity
ballEntity draw ball =
    let
        p =
            Vec3.toRecord ball.position

        v =
            Vec3.toRecord ball.velocity

        -- The round brick is a cylinder: it flies nose-on, its axis along the
        -- line of flight, and spins about that axis as it goes.
        flight =
            if Vec3.length ball.velocity > 0.001 then
                Vec3.normalize ball.velocity

            else
                vec3 0 1 0

        sideAxis =
            if abs (Vec3.getY flight) > 0.98 then
                vec3 1 0 0

            else
                Vec3.normalize (Vec3.cross (vec3 0 1 0) flight)

        flightBasis =
            Mat4.makeBasis (Vec3.cross flight sideAxis) flight sideAxis

        -- Read right to left: centre the 0.6 m tall brick on its own axis,
        -- spin it about that (local Y) axis, lay the axis along the line of
        -- flight, then move it to the ball. The spin must be multiplied on
        -- the right (`Mat4.rotate`), in the brick's own frame: on the left it
        -- would turn the ball's world position about the world origin.
        ballEntities =
            draw.fitted "cannonball"
                (BrickProps.fitHeight 0.6)
                (Mat4.mul (Mat4.makeTranslate3 p.x p.y p.z) flightBasis
                    |> Mat4.rotate (ball.age * 9) (vec3 0 1 0)
                    |> Mat4.translate3 0 -0.3 0
                )
                plain

        smokeEntities =
            if ball.age < 0.4 then
                let
                    phase =
                        ball.age / 0.4

                    smokeRadius =
                        0.3 + phase * 0.6

                    smokeAlpha =
                        clamp 0.0 1.0 (1.0 - phase)
                in
                draw.fitted "plateOpenRound"
                    (BrickProps.fitWidth smokeRadius)
                    (Mat4.makeTranslate3 (p.x - v.x * 0.06) (p.y - 0.1) (p.z - v.z * 0.06))
                    (vec4 0.92 0.93 0.96 smokeAlpha)

            else
                []
    in
    ballEntities ++ smokeEntities


impactEntity : Ctx -> BrickProps.View -> Maybe ( PropModel, Mat4 ) -> CombatImpact -> List WebGL.Entity
impactEntity ctx pv plateRound imp =
    case plateRound of
        Nothing ->
            []

        Just ( prop, fitMat ) ->
            let
                p =
                    Vec3.toRecord imp.position

                t =
                    clamp 0 1 (imp.age / 0.6)

                splashR =
                    0.5 + t * 1.8

                splashH =
                    0.1 + sin (t * pi) * 1.2

                alpha =
                    1.0 - t

                tint =
                    if imp.isHit then
                        vec4 1.0 0.6 0.1 alpha

                    else
                        vec4 0.9 0.96 1.0 alpha

                puff ringI =
                    let
                        angle =
                            toFloat ringI * (2 * pi / 6)

                        px =
                            p.x + cos angle * splashR

                        pz =
                            p.z + sin angle * splashR
                    in
                    BrickProps.draw pv (curveModelMat ctx (Mat4.mul (Mat4.makeTranslate3 px (p.y + splashH) pz) fitMat)) tint 0 prop
            in
            List.concatMap puff (List.range 0 5)


{-| A gold coin in flight (`Sails.Coins`): the catalog's 1x1 round plate
(4073, drawn through its 6141 geometry) in Pearl Gold (LDraw 297), spinning
about its upright and tipped over so its face flashes as it turns. It fades
over the last quarter of its flight.
-}
coinEntity : Draw -> FlyingCoin -> List WebGL.Entity
coinEntity draw coin =
    let
        p =
            Vec3.toRecord coin.position

        turn =
            coin.phase + coin.spin * coin.age

        fade =
            clamp 0 1 ((Coins.lifetime - coin.age) / (0.25 * Coins.lifetime))

        gold =
            BrickLook.colour coinColour
    in
    draw.fitted "coin"
        (BrickProps.fitWidth 0.7)
        (Mat4.makeTranslate3 p.x p.y p.z
            |> rotY turn
            |> rotX (0.9 + 0.5 * sin (2 * turn))
        )
        (vec4 (Vec3.getX gold) (Vec3.getY gold) (Vec3.getZ gold) fade)


{-| LDraw Pearl Gold, the coins' colour.
-}
coinColour : Int
coinColour =
    297



-- MATRIX HELPERS


rotX : Float -> Mat4 -> Mat4
rotX a m =
    Mat4.rotate a (vec3 1 0 0) m


rotY : Float -> Mat4 -> Mat4
rotY a m =
    Mat4.rotate a (vec3 0 1 0) m


rotZ : Float -> Mat4 -> Mat4
rotZ a m =
    Mat4.rotate a (vec3 0 0 1) m



-- MESH BUILDING


type alias Tri =
    ( PropVertex, PropVertex, PropVertex )


face : Vec3 -> Vec3 -> Vec3 -> Vec3 -> Vec3 -> List Tri
face a b c d col =
    let
        n =
            Vec3.normalize (Vec3.cross (Vec3.sub b a) (Vec3.sub c a))

        v p =
            { position = p, normal = n, color = col }
    in
    [ ( v a, v b, v c ), ( v a, v c, v d ) ]


{-| Axis-aligned box from (x0, y0, z0) to (x1, y1, z1).
-}
box : ( Float, Float, Float ) -> ( Float, Float, Float ) -> Vec3 -> List Tri
box ( x0, y0, z0 ) ( x1, y1, z1 ) col =
    let
        p =
            vec3
    in
    List.concat
        [ face (p x0 y1 z0) (p x0 y1 z1) (p x1 y1 z1) (p x1 y1 z0) col
        , face (p x0 y0 z0) (p x1 y0 z0) (p x1 y0 z1) (p x0 y0 z1) col
        , face (p x0 y0 z1) (p x1 y0 z1) (p x1 y1 z1) (p x0 y1 z1) col
        , face (p x1 y0 z0) (p x0 y0 z0) (p x0 y1 z0) (p x1 y1 z0) col
        , face (p x1 y0 z1) (p x1 y0 z0) (p x1 y1 z0) (p x1 y1 z1) col
        , face (p x0 y0 z0) (p x0 y0 z1) (p x0 y1 z1) (p x0 y1 z0) col
        ]


transformTris : Mat4 -> List Tri -> List Tri
transformTris m =
    let
        tv v =
            { v | position = Mat4.transform m v.position, normal = Vec3.normalize (Vec3.sub (Mat4.transform m (Vec3.add v.position v.normal)) (Mat4.transform m v.position)) }
    in
    List.map (\( a, b, c ) -> ( tv a, tv b, tv c ))



-- MESHES


ringMesh : WebGL.Mesh PropVertex
ringMesh =
    let
        n =
            40

        pt r i =
            let
                a =
                    2 * pi * toFloat i / toFloat n
            in
            vec3 (r * sin a) 0 (r * cos a)

        seg i =
            if modBy 2 i == 0 then
                face (pt 0.9 i) (pt 0.9 (i + 1)) (pt 1.0 (i + 1)) (pt 1.0 i) white
                    |> List.map (\( a, b, c ) -> ( a, c, b ))
                    |> List.map (\( a, b, c ) -> ( { a | normal = vec3 0 1 0 }, { b | normal = vec3 0 1 0 }, { c | normal = vec3 0 1 0 } ))

            else
                []
    in
    WebGL.triangles (List.range 0 (n - 1) |> List.concatMap seg)


{-| Sweeping torch beam mesh: 2 triangles extending from z = 0 to z = 90.
-}
lighthouseBeamMesh : WebGL.Mesh PropVertex
lighthouseBeamMesh =
    let
        p =
            vec3
    in
    WebGL.triangles
        (face (p -0.5 -0.4 0) (p 0.5 0.4 0) (p 9 1.8 90) (p -9 -1.8 90) white)



-- WEATHER


{-| Spray thrown up at the bow when the boat drives through a rough sea:
authentic LEGO 1x1 round plates.
-}
sprayEntities : Ctx -> Draw -> Float -> RenderBoat -> List WebGL.Entity
sprayEntities ctx draw time rb =
    let
        s =
            rb.state

        p =
            Vec3.toRecord s.position

        rough =
            clamp 0 1 ((ctx.sea - 1.1) / 1.2) * clamp 0 1 ((s.speed - 2) / 5)

        crestRough =
            if ctx.sea > 1.2 then
                max 0.05 (max rough (clamp 0 1 ((ctx.sea - 1.1) / 1.2) * 0.5))

            else
                rough

        rad =
            degrees s.heading

        puff i =
            let
                phase =
                    fract (time * 1.8 + toFloat i * 0.5)

                side =
                    if i == 0 then
                        1

                    else
                        -1

                distAlong =
                    2.0 + phase * 0.4

                sprayH =
                    0.05 + sin (phase * pi) * 0.35 * crestRough
            in
            draw.fitted "plateRound"
                (BrickProps.fitWidth 0.35)
                (Mat4.makeTranslate3
                    (p.x + sin rad * distAlong + side * cos rad * (0.6 + phase * 0.3))
                    (p.y + sprayH)
                    (p.z + cos rad * distAlong - side * sin rad * (0.6 + phase * 0.3))
                )
                (vec4 1.0 1.0 1.0 (1.0 - phase * 0.5))
    in
    if rough > 0.03 || ctx.sea > 1.2 then
        puff 0 ++ puff 1

    else
        []


{-| Dynamic LEGO brick foam wake trailing behind a boat when moving:
authentic 1x1 round plates and open-stud plates floating on the water surface.
-}
wakeEntities :
    Ctx
    -> BrickProps.View
    -> { plateRound : Maybe ( PropModel, Mat4 ), plateOpenRound : Maybe ( PropModel, Mat4 ) }
    -> Float
    -> RenderBoat
    -> List WebGL.Entity
wakeEntities ctx pv wakeProps time rb =
    let
        s =
            rb.state

        p =
            Vec3.toRecord s.position

        speed =
            s.speed
    in
    if speed > 0.4 then
        let
            rad =
                degrees s.heading

            tier i =
                let
                    chosen =
                        if modBy 2 i == 0 then
                            wakeProps.plateRound

                        else
                            wakeProps.plateOpenRound
                in
                case chosen of
                    Nothing ->
                        []

                    Just ( prop, fitMat ) ->
                        let
                            phase =
                                fract (time * 1.6 + toFloat i * 0.33)

                            dist =
                                1.4 + toFloat i * 1.2 + phase * 0.6

                            spread =
                                0.4 + toFloat i * 0.35

                            tint =
                                vec4 0.9 0.96 1.0 (1.0 - phase * 0.6)

                            wakePuff side =
                                let
                                    wx =
                                        p.x - sin rad * dist + side * cos rad * spread

                                    wz =
                                        p.z - cos rad * dist - side * sin rad * spread
                                in
                                BrickProps.draw pv (curveModelMat ctx (Mat4.mul (Mat4.makeTranslate3 wx 0.03 wz) fitMat)) tint 0 prop
                        in
                        wakePuff 1 ++ wakePuff -1
        in
        if Vec3.distance ctx.eye s.position > 45 then
            tier 0 ++ tier 2

        else
            tier 0 ++ tier 1 ++ tier 2 ++ tier 3

    else
        []


fract : Float -> Float
fract x =
    x - toFloat (floor x)


{-| A lightning bolt far off on the bearing of the last strike, while its
flash lasts.
-}
boltEntities : Ctx -> Conditions -> List WebGL.Entity
boltEntities ctx weather =
    if weather.flash > 0.25 then
        let
            e =
                Vec3.toRecord ctx.eye

            rad =
                degrees weather.bolt
        in
        [ ocean ctx
            (Mat4.makeTranslate3 (e.x + sin rad * 150) 0 (e.z + cos rad * 150) |> rotY rad)
            (vec3 1 1 1)
            boltMesh
        ]

    else
        []


{-| Rain falling around the camera: the streaks of `Game.Precipitation`,
drawn with the ocean shader.
-}
rainEntities : Ctx -> Float -> Conditions -> List WebGL.Entity
rainEntities ctx time weather =
    let
        field =
            { eye = ctx.eye
            , time = time
            , windSpeed = weather.wind.speed
            , windDirection = weather.wind.direction
            }
    in
    case weather.precip of
        Weather.RainFall ->
            Precipitation.transforms weather.rain field
                |> List.map (\m -> ocean ctx m (vec3 0.88 0.92 0.98) rainMesh)

        -- Snow: white flakes drifting down slowly.
        Weather.SnowFall ->
            Precipitation.transforms weather.rain { field | time = time * 0.25, windSpeed = 0.5 * weather.wind.speed }
                |> List.map (\m -> ocean ctx m (vec3 1 1 1) snowMesh)


rainHeight : Float
rainHeight =
    Precipitation.streakHeight


{-| Rain streaks scattered through a 70 x 30 x 70 m box around the origin,
at fixed pseudo-random places, none right at the camera.
-}
rainMesh : WebGL.Mesh PropVertex
rainMesh =
    fallMesh 0.012 0.8


{-| Snowflakes: the rain's places, as small cubes instead of long streaks.
-}
snowMesh : WebGL.Mesh PropVertex
snowMesh =
    fallMesh 0.06 0.12


fallMesh : Float -> Float -> WebGL.Mesh PropVertex
fallMesh halfWidth length =
    let
        pick i k =
            fract (sin (toFloat i * 12.9898 + toFloat k * 78.233) * 43758.5453)

        streak i =
            let
                x =
                    (pick i 1 - 0.5) * 70

                y =
                    (pick i 2 - 0.5) * rainHeight

                z0 =
                    (pick i 3 - 0.5) * 70

                -- Keep the streaks out of the few metres around the camera,
                -- where one would cross the screen like a pole.
                z =
                    if abs x < 9 && abs z0 < 9 then
                        z0 + 18

                    else
                        z0
            in
            box ( x - halfWidth, y, z - halfWidth ) ( x + halfWidth, y + length, z + halfWidth ) white
    in
    WebGL.triangles (List.concatMap streak (List.range 0 449))


{-| A jagged bolt from the cloud base to the sea, 80 m tall.
-}
boltMesh : WebGL.Mesh PropVertex
boltMesh =
    let
        pts =
            [ ( 0, 80 ), ( 4, 64 ), ( -2, 50 ), ( 5, 34 ), ( -1, 20 ), ( 3, 8 ), ( 0, 0 ) ]

        seg ( ( x0, y0 ), ( x1, y1 ) ) =
            let
                dx =
                    x1 - x0

                dy =
                    y1 - y0

                len =
                    sqrt (dx * dx + dy * dy)
            in
            box ( -0.6, 0, -0.6 ) ( 0.6, len, 0.6 ) (vec3 0.95 0.95 1)
                |> transformTris
                    (Mat4.makeTranslate3 x0 y0 0
                        |> Mat4.rotate (atan2 -dx dy) (vec3 0 0 1)
                    )
    in
    WebGL.triangles
        (List.concatMap seg (List.map2 Tuple.pair pts (List.drop 1 pts)))
