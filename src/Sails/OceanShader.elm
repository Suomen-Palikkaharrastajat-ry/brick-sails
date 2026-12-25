module Sails.OceanShader exposing
    ( Ctx
    , PropVertex
    , fogFar
    , fogNear
    , fovY
    , horizonColour
    , islandEntity
    , makeCtx
    , oceanEntity
    , propEntity
    , propView
    , skyEntity
    , sunDirection
    , visibility
    , withCourse
    , withCurvature
    , withMap
    , withMobile
    , withPerspective
    , withQuality
    , withWeather
    , worldCurvature
    )

{-| WebGL shaders for Brick Sails: a tropical sea of turquoise studded plates
on the swell of `Sails.Physics.seaElevation`, stepped studded brick island
shells (`islandEntity`), and the brick sky (all three using the shared brick
look of `Game.BrickLook`), the camera, sun and fog the brick-built props are
drawn with (`propView`), and one flat-shaded shader for the course markers.
The weather (`withWeather`) raises the sea, darkens the
sea, sky, islands and light under storm clouds, pulls the fog in and lights
everything up in a lightning flash. The course (`withCourse`) sets the map's sea
and sky colours (`Sails.World.SeaPalette`), where the sea is centred and the
islands the lagoon and the surf ring; `withMap` sets only the colours (the
shipyard preview).
-}

import Game.BrickLook as BrickLook
import Game.BrickProps as BrickProps
import Game.MapParams exposing (MapParams)
import Game.Quality exposing (QualityTier(..))
import Math.Matrix4 as Mat4 exposing (Mat4)
import Math.Vector2 exposing (Vec2)
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Math.Vector4 exposing (Vec4, vec4)
import Sails.IslandMesh exposing (IslandVertex)
import Sails.Quality as Quality
import Sails.Scenery as Scenery
import Sails.Types exposing (Course, Island)
import Sails.World as World exposing (SeaPalette)
import WebGL
import WebGL.Settings
import WebGL.Settings.DepthTest as DepthTest


{-| Per-frame camera context shared by all entities.
-}
type alias Ctx =
    { view : Mat4
    , perspective : Mat4
    , eye : Vec3
    , time : Float
    , sea : Float
    , gloom : Float
    , flash : Float
    , fog : Float
    , palette : SeaPalette
    , centre : ( Float, Float )
    , isles : List Vec4
    , mobile : Bool
    , quality : QualityTier
    , curvature : Float
    }


{-| Convex globe curvature (`y += dot(d, d) * worldCurvature`, negative so
distant sea, islands, and ships curve downward below the horizon).
-}
worldCurvature : Float
worldCurvature =
    -0.00018


{-| Override the world curvature (e.g. `0` for flat shipyard previews).
-}
withCurvature : Float -> Ctx -> Ctx
withCurvature curvature ctx =
    { ctx | curvature = curvature }


{-| Weather for the shaders: `sea` state (1 normal, see
`Sails.Physics.seaElevation`), `gloom` 0..1 (storm clouds: darker sky, sea
and light, closer fog), lightning `flash` 0..1 and how far the `fog` reaches
(1 normal).
-}
withWeather : { a | sea : Float, gloom : Float, flash : Float, fog : Float } -> Ctx -> Ctx
withWeather w ctx =
    { ctx | sea = w.sea, gloom = clamp 0 1 w.gloom, flash = clamp 0 1 w.flash, fog = clamp 0.2 1.5 w.fog }


{-| The course for the shaders: the sea and sky colours of its map, the sea
centred on its arena, and its largest islands (at most `maxIsles`) for the
lagoon colour and the surf round their shores.
-}
withCourse : Course -> Ctx -> Ctx
withCourse course ctx =
    let
        coloured =
            withMap course.map ctx
    in
    { coloured
        | centre = ( course.arena.x, course.arena.z )
        , isles =
            course.islands
                |> List.sortBy (\i -> negate i.radius)
                |> List.take maxIsles
                |> List.map islandVec
    }


{-| The sea and sky colours of a map (`Sails.World.seaPalette`), with
nothing else of its course: the shipyard preview's open water.
-}
withMap : MapParams -> Ctx -> Ctx
withMap map ctx =
    { ctx | palette = World.seaPalette map }


{-| Enable or disable mobile performance mode for the shaders (tighter fog,
smaller water mesh snapped to the camera, and simplified water shading).
-}
withMobile : Bool -> Ctx -> Ctx
withMobile mobile ctx =
    { ctx
        | mobile = mobile
        , quality =
            if mobile then
                Balanced

            else
                High
    }


{-| Set the 3-tier rendering quality (`High`, `Balanced`, `Low`).
-}
withQuality : QualityTier -> Ctx -> Ctx
withQuality quality ctx =
    { ctx | quality = quality, mobile = quality /= High }


{-| Replace the context's perspective projection matrix so an embedded world
backdrop matches `Studio.Core`'s exact aspect ratio and depth range.
-}
withPerspective : Mat4 -> Ctx -> Ctx
withPerspective perspective ctx =
    { ctx | perspective = perspective }


islandVec : Island -> Vec4
islandVec isl =
    vec4 isl.x isl.z isl.radius 0


{-| How many islands the sea shader knows about.
-}
maxIsles : Int
maxIsles =
    12


{-| An island far off the sea, for the unused island slots.
-}
noIsle : Vec4
noIsle =
    vec4 0 0 -10000 0


isleAt : Int -> List Vec4 -> Vec4
isleAt i isles =
    List.drop i isles |> List.head |> Maybe.withDefault noIsle


{-| The camera's field of view, top to bottom, in degrees.
-}
fovY : Float
fovY =
    45.0


makeCtx : { eye : Vec3, target : Vec3 } -> Float -> Int -> Int -> Ctx
makeCtx cam time width height =
    let
        aspect =
            toFloat (max 1 width) / toFloat (max 1 height)
    in
    { view = Mat4.makeLookAt cam.eye cam.target (vec3 0 1 0)
    , perspective = Mat4.makePerspective fovY aspect 0.5 1500
    , eye = cam.eye
    , time = time
    , sea = 1
    , gloom = 0
    , flash = 0
    , fog = 1
    , palette = World.seaPalette { biome = Game.MapParams.Desert, season = Game.MapParams.Summer, weather = Game.MapParams.Clear, seed = 1 }
    , centre = ( 0, 95 )
    , isles = []
    , mobile = False
    , quality = High
    , curvature = worldCurvature
    }


{-| Direction towards the sun, shared by the sea, the props and the boats.
-}
sunDirection : Vec3
sunDirection =
    sunDir


sunDir : Vec3
sunDir =
    Vec3.normalize (vec3 0.45 0.85 0.35)



-- OCEAN


type alias WaterVertex =
    { position : Vec3 }


type alias WaterUniforms =
    { u_view : Mat4
    , u_perspective : Mat4
    , u_time : Float
    , u_sea : Float
    , u_deep : Vec3
    , u_shallow : Vec3
    , u_cap : Vec3
    , u_eyePos : Vec3
    , u_sunDir : Vec3
    , u_fogColor : Vec3
    , u_fogNear : Float
    , u_fogFar : Float
    , u_fogMax : Float
    , u_skyAmbient : Vec3
    , u_groundAmbient : Vec3
    , u_studPitch : Float
    , u_plateStuds : Float
    , u_gloss : Float
    , u_mobile : Float
    , u_centre : Vec3
    , u_lagoon : Vec3
    , u_isl0 : Vec4
    , u_isl1 : Vec4
    , u_isl2 : Vec4
    , u_isl3 : Vec4
    , u_isl4 : Vec4
    , u_isl5 : Vec4
    , u_isl6 : Vec4
    , u_isl7 : Vec4
    , u_isl8 : Vec4
    , u_isl9 : Vec4
    , u_isl10 : Vec4
    , u_isl11 : Vec4
    , u_curvature : Float
    }


{-| The low grey ceiling of storm clouds.
-}
stormColour : Vec3
stormColour =
    vec3 0.34 0.38 0.44


mixV : Vec3 -> Vec3 -> Float -> Vec3
mixV a b f =
    Vec3.add (Vec3.scale (1 - f) a) (Vec3.scale f b)


{-| Subtle warm sunlit heat-haze for clear horizons.
-}
warmHaze : Vec3
warmHaze =
    vec3 0.96 0.92 0.84


{-| The sky colour at the horizon (and of the fog) in this weather: warm
heat-haze on clear sunny days, grey under storm clouds, white in a lightning
flash.
-}
horizonColour : Ctx -> Vec3
horizonColour ctx =
    let
        clearness =
            (1 - ctx.gloom) * clamp 0 1 ((ctx.fog - 0.65) / 0.35)

        sunnyHorizon =
            mixV ctx.palette.horizon warmHaze (0.14 * clearness)
    in
    Vec3.add (mixV sunnyHorizon stormColour ctx.gloom) (Vec3.scale (0.5 * ctx.flash) (vec3 1 1 1))


{-| Fog of the sea and the props: none near the boats, all sky colour at the
edge of the world. Storm clouds pull it in, and so does a foggy map (`fog`).
-}
fogNear : Ctx -> Float
fogNear ctx =
    let
        s =
            Quality.settings ctx.quality
    in
    (s.fogNearScale - s.fogNearGloom * ctx.gloom) * ctx.fog


fogFar : Ctx -> Float
fogFar ctx =
    let
        s =
            Quality.settings ctx.quality
    in
    (s.fogFarScale - s.fogFarGloom * ctx.gloom) * ctx.fog


{-| How far one can see, in metres: where the fog has turned everything to
sky colour (`fogFar`). About 340 m on a clear day; a fog map (fogScale 0.55,
gloom 0.1) keeps about 179 m.
-}
visibility : Ctx -> Float
visibility =
    fogFar


{-| How much a lightning flash brightens what it lights.
-}
flashLight : Ctx -> Vec3 -> Vec3
flashLight ctx colour =
    Vec3.add colour (Vec3.scale (0.6 * ctx.flash) (vec3 0.55 0.6 0.7))


{-| 64 x 64 grid of 12 m cells, centred on the origin; the shader moves it
to the course's arena (`u_centre`).

Indexed: each of the 65 x 65 grid points is one vertex shared by the six
triangles round it, so the heavy wave vertex shader runs 4,225 times a frame
instead of once per triangle corner (24,576). The triangles are the same.

-}
buildWaterMesh : Int -> WebGL.Mesh WaterVertex
buildWaterMesh n =
    buildWaterMeshWithStep 12.0 n


buildWaterMeshWithStep : Float -> Int -> WebGL.Mesh WaterVertex
buildWaterMeshWithStep step n =
    let
        half =
            toFloat n * step / 2

        -- Grid point (i, j) is vertex i * (n + 1) + j.
        vertices =
            List.range 0 n
                |> List.concatMap
                    (\i ->
                        List.range 0 n
                            |> List.map (\j -> { position = vec3 (toFloat i * step - half) 0 (toFloat j * step - half) })
                    )

        at i j =
            i * (n + 1) + j

        quad i j =
            [ ( at i j, at i (j + 1), at (i + 1) j ), ( at (i + 1) j, at i (j + 1), at (i + 1) (j + 1) ) ]
    in
    List.range 0 (n - 1)
        |> List.concatMap (\i -> List.range 0 (n - 1) |> List.concatMap (quad i))
        |> WebGL.indexedTriangles vertices


waterMesh : WebGL.Mesh WaterVertex
waterMesh =
    buildWaterMesh 64


{-| Smaller 36 x 36 grid at 12 m step for mobile devices, snapped to the
camera's 12 m cell.
-}
mobileWaterMesh : WebGL.Mesh WaterVertex
mobileWaterMesh =
    buildWaterMesh 36


{-| Minimal 24 x 24 grid for low-quality / low-memory devices.
-}
lowWaterMesh : WebGL.Mesh WaterVertex
lowWaterMesh =
    buildWaterMeshWithStep 18.0 24


{-| The sea: bright translucent 1 x 2 LEGO tiles layered over blue studded
baseplates (`waterFragmentShader`), dark azure in the troughs and light
turquoise on the crests, with white caps on the highest crests, rising and
falling with the swell. Under storm clouds the plates are a dull grey-blue and
the sea loses its sheen.
-}
oceanEntity : Ctx -> WebGL.Entity
oceanEntity ctx =
    let
        s =
            Quality.settings ctx.quality

        eye =
            Vec3.toRecord ctx.eye

        snap v =
            toFloat (floor (v / 12.0)) * 12.0

        centre =
            if s.snapWater then
                vec3 (snap eye.x) 0 (snap eye.z)

            else
                vec3 (Tuple.first ctx.centre) 0 (Tuple.second ctx.centre)

        mesh =
            case ctx.quality of
                High ->
                    waterMesh

                Balanced ->
                    mobileWaterMesh

                Low ->
                    lowWaterMesh
    in
    WebGL.entityWith [ DepthTest.default ]
        waterVertexShader
        waterFragmentShader
        mesh
        { u_view = ctx.view
        , u_perspective = ctx.perspective
        , u_time = ctx.time
        , u_sea = ctx.sea
        , u_deep = flashLight ctx (mixV ctx.palette.deep (vec3 0.05 0.16 0.24) ctx.gloom)
        , u_shallow = flashLight ctx (mixV ctx.palette.shallow (vec3 0.16 0.3 0.38) ctx.gloom)
        , u_cap = flashLight ctx (mixV ctx.palette.cap (vec3 0.7 0.76 0.8) ctx.gloom)
        , u_eyePos = ctx.eye
        , u_sunDir = sunDir
        , u_fogColor = horizonColour ctx
        , u_fogNear = fogNear ctx
        , u_fogFar = fogFar ctx
        , u_fogMax = 1
        , u_skyAmbient = horizonColour ctx
        , u_groundAmbient = mixV (vec3 0.32 0.44 0.46) (vec3 0.15 0.18 0.22) ctx.gloom
        , u_studPitch = 20 * Scenery.metersPerLdu
        , u_plateStuds = 16
        , u_gloss = 0.7 * (1 - 0.6 * ctx.gloom)
        , u_mobile = (Quality.settings ctx.quality).shaderQuality
        , u_centre = centre
        , u_lagoon = mixV ctx.palette.lagoon (vec3 0.16 0.3 0.38) ctx.gloom
        , u_isl0 = isleAt 0 ctx.isles
        , u_isl1 = isleAt 1 ctx.isles
        , u_isl2 = isleAt 2 ctx.isles
        , u_isl3 = isleAt 3 ctx.isles
        , u_isl4 = isleAt 4 ctx.isles
        , u_isl5 = isleAt 5 ctx.isles
        , u_isl6 = isleAt 6 ctx.isles
        , u_isl7 = isleAt 7 ctx.isles
        , u_isl8 = isleAt 8 ctx.isles
        , u_isl9 = isleAt 9 ctx.isles
        , u_isl10 = isleAt 10 ctx.isles
        , u_isl11 = isleAt 11 ctx.isles
        , u_curvature = ctx.curvature
        }


waterVertexShader : WebGL.Shader WaterVertex WaterUniforms BrickLook.SurfaceVaryings
waterVertexShader =
    [glsl|
        precision mediump float;
        attribute vec3 position;
        uniform mat4 u_view;
        uniform mat4 u_perspective;
        uniform float u_time;
        uniform float u_sea;
        uniform vec3 u_deep;
        uniform vec3 u_shallow;
        uniform vec3 u_cap;
        uniform vec3 u_centre;
        uniform vec3 u_lagoon;
        uniform vec3 u_eyePos;
        uniform float u_curvature;
        uniform vec4 u_isl0;
        uniform vec4 u_isl1;
        uniform vec4 u_isl2;
        uniform vec4 u_isl3;
        uniform vec4 u_isl4;
        uniform vec4 u_isl5;
        uniform vec4 u_isl6;
        uniform vec4 u_isl7;
        uniform vec4 u_isl8;
        uniform vec4 u_isl9;
        uniform vec4 u_isl10;
        uniform vec4 u_isl11;
        varying vec3 v_worldPos;
        varying vec3 v_normal;
        varying vec3 v_color;
        varying float v_studs;

        // Same sea as Sails.Physics.seaElevation.
        float seaHeight(vec2 p, float t) {
            float k1 = 6.28318 / 36.0;
            float k2 = 6.28318 / 22.0;
            float k0 = 6.28318 / 64.0;
            float kg = 6.28318 / 150.0;
            float g = max(0.0, sin(kg * (p.y * 0.9 + p.x * 0.4) - kg * 1.5 * t));
            float g2 = g * g;
            float grp = 1.0 + 0.5 * g2 * g2;
            return u_sea * grp * (0.22 * sin(k1 * (p.y * 0.9 + p.x * 0.4) - k1 * 3.0 * t)
                                + 0.10 * sin(k2 * (p.x * 0.8 - p.y * 0.5) - k2 * 2.4 * t))
                 + 0.45 * max(0.0, u_sea - 1.0) * sin(k0 * (p.x * 0.3 + p.y * 0.95) - k0 * 4.2 * t);
        }

        float isle(vec2 p, vec4 i) {
            return length(p - i.xy) - i.z;
        }

        float distToIslands(vec2 p) {
            float d = isle(p, u_isl0);
            d = min(d, isle(p, u_isl1));
            d = min(d, isle(p, u_isl2));
            d = min(d, isle(p, u_isl3));
            d = min(d, isle(p, u_isl4));
            d = min(d, isle(p, u_isl5));
            d = min(d, isle(p, u_isl6));
            d = min(d, isle(p, u_isl7));
            d = min(d, isle(p, u_isl8));
            d = min(d, isle(p, u_isl9));
            d = min(d, isle(p, u_isl10));
            d = min(d, isle(p, u_isl11));
            return d;
        }

        void main () {
            vec2 q = position.xz + u_centre.xz;
            float h = seaHeight(q, u_time);

            // Slope of the two swells and the storm swell, scaled by the wave
            // set, for the normal (the set envelope itself is long and flat).
            float k1 = 6.28318 / 36.0;
            float k2 = 6.28318 / 22.0;
            float k0 = 6.28318 / 64.0;
            float kg = 6.28318 / 150.0;
            float a1 = k1 * (q.y * 0.9 + q.x * 0.4) - k1 * 3.0 * u_time;
            float a2 = k2 * (q.x * 0.8 - q.y * 0.5) - k2 * 2.4 * u_time;
            float a0 = k0 * (q.x * 0.3 + q.y * 0.95) - k0 * 4.2 * u_time;
            float sg = max(0.0, sin(kg * (q.y * 0.9 + q.x * 0.4) - kg * 1.5 * u_time));
            float sg2 = sg * sg;
            float s = u_sea * (1.0 + 0.5 * sg2 * sg2);
            float storm = 0.45 * max(0.0, u_sea - 1.0);
            float dx = s * (0.22 * k1 * 0.4 * cos(a1) + 0.10 * k2 * 0.8 * cos(a2)) + storm * k0 * 0.3 * cos(a0);
            float dz = s * (0.22 * k1 * 0.9 * cos(a1) - 0.10 * k2 * 0.5 * cos(a2)) + storm * k0 * 0.95 * cos(a0);

            // Height relative to the sea state, for the colour and the caps.
            float hn = h / max(0.6, s + storm * 3.0);
            vec3 col = mix(u_deep, u_shallow, smoothstep(-0.25, 0.3, hn));

            // Shallow turquoise lagoon around islands.
            float dShore = distToIslands(q);
            float lagoon = 1.0 - smoothstep(0.0, 20.0, max(0.0, dShore));
            vec3 lagoonColor = mix(u_shallow, u_lagoon, 0.75);
            col = mix(col, lagoonColor, lagoon * 0.8);

            // White caps: a little lower down the waves as the sea gets up.
            float capLine = 0.31 - 0.05 * clamp(u_sea - 1.0, 0.0, 1.5);
            float crest = smoothstep(capLine - 0.04, capLine + 0.04, hn);

            // Shoreline beach surf foam lapping at the sand.
            float surfWave = sin(u_time * 2.6 - dShore * 1.4);
            float surfFoam = smoothstep(0.45, 0.9, surfWave) * (1.0 - smoothstep(0.0, 5.0, max(0.0, dShore)));
            float foam = clamp(crest * 0.35 + surfFoam * 0.8, 0.0, 1.0);

            vec3 p = vec3(q.x, h, q.y);
            vec2 d = p.xz - u_eyePos.xz;
            p.y += dot(d, d) * u_curvature;
            v_worldPos = p;
            v_normal = normalize(vec3(-dx, 1.0, -dz));
            v_color = mix(col, u_cap, foam);
            v_studs = 1.0;
            gl_Position = u_perspective * u_view * vec4(p, 1.0);
        }
    |]


waterFragmentShader : WebGL.Shader {} WaterUniforms BrickLook.SurfaceVaryings
waterFragmentShader =
    [glsl|
        precision mediump float;

        uniform vec3 u_eyePos;
        uniform vec3 u_sunDir;
        uniform vec3 u_fogColor;
        uniform float u_fogNear;
        uniform float u_fogFar;
        uniform float u_fogMax;
        uniform vec3 u_skyAmbient;
        uniform vec3 u_groundAmbient;
        uniform float u_studPitch;
        uniform float u_plateStuds;
        uniform float u_gloss;
        uniform float u_mobile;

        varying vec3 v_worldPos;
        varying vec3 v_normal;
        varying vec3 v_color;
        varying float v_studs;

        float hash(vec2 p) {
            return fract(sin(dot(p, vec2(127.1, 311.7))) * 43758.5453);
        }

        void main() {
            vec3 toEye = u_eyePos - v_worldPos;
            float dist = length(toEye);
            float fog = smoothstep(u_fogNear, u_fogFar, dist) * u_fogMax;
            if (fog >= 0.999) {
                gl_FragColor = vec4(u_fogColor, 1.0);
                return;
            }

            vec3 viewDir = toEye / max(dist, 0.001);
            vec3 n = normalize(v_normal);
            vec3 sun = normalize(u_sunDir);
            vec2 sunXZ = normalize(sun.xz + vec2(0.0001, 0.0));

            // Stud coordinates at 1:1 brick pitch (0.70 m). Fade out before
            // sub-pixel aliasing (~1.5-2 px) and at grazing view angles.
            vec2 uv = v_worldPos.xz / u_studPitch;
            float angleFade = smoothstep(0.06, 0.19, abs(viewDir.y));
            float studEnd = u_mobile > 0.5 ? 18.0 : u_studPitch * 49.0;
            float studStart = u_mobile > 0.5 ? 9.0 : u_studPitch * 18.0;
            float tileEnd = u_mobile > 0.5 ? 28.0 : u_studPitch * 73.0;
            float tileStart = u_mobile > 0.5 ? 14.0 : u_studPitch * 26.0;
            float studFade = u_mobile > 1.5 ? 0.0 : (1.0 - smoothstep(studStart, studEnd, dist)) * angleFade;
            float tileFade = u_mobile > 1.5 ? 0.0 : (1.0 - smoothstep(tileStart, tileEnd, dist)) * angleFade;

            // 1. Underlying blue studded plates (seen softly through the tiles).
            vec3 plateCol = v_color;
            float underLight = 1.0;
            float underHighlight = 0.0;
            if (studFade > 0.001) {
                vec2 c = fract(uv) - 0.5;
                float d = length(c);
                float studTop = 1.0 - smoothstep(0.26, 0.31, d);
                float studShadow = (1.0 - smoothstep(0.26, 0.34, length(c + sunXZ * 0.14))) * (1.0 - studTop);
                float studRim = smoothstep(0.18, 0.29, d) * studTop * max(0.0, dot(c / max(d, 0.001), sunXZ));
                underLight *= 1.0 - 0.22 * studShadow * studFade;
                underLight *= 1.0 - 0.14 * smoothstep(0.25, 0.3, d) * (1.0 - smoothstep(0.3, 0.35, d)) * studFade;
                underHighlight = studTop * (0.04 + 0.14 * studRim) * studFade;
            }

            // 2. Bright translucent 1 x 2 tiles in running bond on top.
            float light = underLight;
            vec3 col = mix(plateCol, mix(plateCol, vec3(0.72, 0.96, 1.0), 0.45), 0.52);
            float bevel = 0.0;
            vec3 tileN = n;
            if (tileFade > 0.001) {
                float row = floor(uv.y);
                float tx = uv.x + mod(row, 2.0) * 1.0;
                vec2 tileId = vec2(floor(tx / 2.0), row);
                float tileHash = hash(tileId + 13.0);
                float tileHash2 = hash(tileId + 41.0);
                vec2 inTile = vec2(tx - tileId.x * 2.0, uv.y - row);
                float tileEdge = min(min(inTile.x, 2.0 - inTile.x), min(inTile.y, 1.0 - inTile.y));

                float tileSeam = mix(0.84, 1.0, smoothstep(0.02, 0.07, tileEdge));
                bevel = smoothstep(0.03, 0.07, tileEdge) * (1.0 - smoothstep(0.07, 0.16, tileEdge));
                light *= mix(1.0, tileSeam, tileFade);

                // Translucent tint + brighter edge refraction over the blue plate underneath.
                vec3 transTint = mix(plateCol, vec3(0.72, 0.96, 1.0), 0.38 + 0.14 * tileHash);
                col = mix(plateCol, transTint, 0.52 + 0.18 * tileFade);
                col += vec3(0.09, 0.12, 0.14) * bevel * tileFade;

                // Micro-tilted normal per tile so translucent tiles catch distinct glints.
                tileN = normalize(n + vec3((tileHash - 0.5) * 0.11, 0.0, (tileHash2 - 0.5) * 0.11) * tileFade);
            }
            float hemi = clamp(tileN.y * 0.5 + 0.5, 0.0, 1.0);
            vec3 amb = mix(u_groundAmbient, u_skyAmbient, hemi) * 0.46;
            float diff = max(dot(tileN, sun), 0.0) * 0.72;
            vec3 halfDir = normalize(sun + viewDir);
            float ndoth = max(dot(tileN, halfDir), 0.0);
            float n2 = ndoth * ndoth;
            float n4 = n2 * n2;
            float n8 = n4 * n4;
            float n12 = n8 * n4;
            float n16 = n8 * n8;
            float spec;
            if (u_mobile > 0.5) {
                spec = n16 * 0.45;
            } else {
                float n18 = n16 * n2;
                float n32 = n16 * n16;
                float n64 = n32 * n32;
                float n110 = n64 * n32 * n12 * n2;
                spec = n110 * 0.52 + n18 * 0.16;
            }
            float bevelGlint = bevel * (0.1 + 0.18 * n12) * tileFade * tileFade;
            vec3 lit = col * (amb + vec3(0.34 + diff)) * light + vec3(underHighlight * 0.65 + spec + bevelGlint);

            float f1 = 1.0 - max(dot(tileN, viewDir), 0.0);
            float f2 = f1 * f1;
            float fresnel = u_gloss * f2 * f1 * sqrt(f1);
            lit = mix(lit, u_skyAmbient, clamp(fresnel, 0.0, 0.62));

            gl_FragColor = vec4(mix(lit, u_fogColor, fog), 1.0);
        }
    |]



-- ISLANDS


type alias IslandUniforms =
    { u_model : Mat4
    , u_view : Mat4
    , u_perspective : Mat4
    , u_tint : Vec3
    , u_eyePos : Vec3
    , u_sunDir : Vec3
    , u_fogColor : Vec3
    , u_fogNear : Float
    , u_fogFar : Float
    , u_fogMax : Float
    , u_skyAmbient : Vec3
    , u_groundAmbient : Vec3
    , u_studPitch : Float
    , u_plateStuds : Float
    , u_gloss : Float
    , u_mobile : Float
    , u_curvature : Float
    }


{-| Draw a procedural stepped island shell (`Sails.IslandMesh`) using the
dedicated `islandFragmentShader` (matching `Game.BrickLook.surfaceFragmentShader`'s
sun, hemisphere ambient, specular, and fog, plus subtle plate/brick mortar
courses on vertical walls, without drawing duplicate 2D painted studs on top of
the real 3D studs).
-}
islandEntity : Ctx -> Island -> WebGL.Mesh IslandVertex -> WebGL.Entity
islandEntity ctx isl mesh =
    WebGL.entityWith
        [ DepthTest.default
        , WebGL.Settings.cullFace WebGL.Settings.back
        ]
        islandVertexShader
        islandFragmentShader
        mesh
        { u_model = Mat4.makeTranslate3 isl.x 0 isl.z
        , u_view = ctx.view
        , u_perspective = ctx.perspective
        , u_tint = flashLight ctx (mixV (vec3 1 1 1) (vec3 0.65 0.68 0.75) ctx.gloom)
        , u_eyePos = ctx.eye
        , u_sunDir = sunDir
        , u_fogColor = horizonColour ctx
        , u_fogNear = fogNear ctx
        , u_fogFar = fogFar ctx
        , u_fogMax = 1
        , u_skyAmbient = horizonColour ctx
        , u_groundAmbient = mixV (vec3 0.32 0.44 0.46) (vec3 0.15 0.18 0.22) ctx.gloom
        , u_studPitch = 20 * Scenery.metersPerLdu
        , u_plateStuds = 16
        , u_gloss = 0.05
        , u_mobile = (Quality.settings ctx.quality).shaderQuality
        , u_curvature = ctx.curvature
        }


type alias IslandVaryings =
    { v_worldPos : Vec3
    , v_localXZ : Vec2
    , v_normal : Vec3
    , v_color : Vec3
    , v_studs : Float
    }


islandFragmentShader : WebGL.Shader {} IslandUniforms IslandVaryings
islandFragmentShader =
    [glsl|
        precision mediump float;

        uniform vec3 u_eyePos;
        uniform vec3 u_sunDir;
        uniform vec3 u_fogColor;
        uniform float u_fogNear;
        uniform float u_fogFar;
        uniform float u_fogMax;
        uniform vec3 u_skyAmbient;
        uniform vec3 u_groundAmbient;
        uniform float u_studPitch;
        uniform float u_gloss;
        uniform float u_mobile;

        varying vec3 v_worldPos;
        varying vec2 v_localXZ;
        varying vec3 v_normal;
        varying vec3 v_color;
        varying float v_studs;

        void main() {
            vec3 toEye = u_eyePos - v_worldPos;
            float dist = length(toEye);
            float fog = smoothstep(u_fogNear, u_fogFar, dist) * u_fogMax;
            if (fog >= 0.999) {
                gl_FragColor = vec4(u_fogColor, 1.0);
                return;
            }

            vec3 n = normalize(v_normal);
            vec3 col = v_color;
            vec3 sun = normalize(u_sunDir);

            float upward = smoothstep(0.55, 0.85, n.y);
            float light = 1.0;

            float wallFactor = 1.0 - upward;
            float mortarFade = 1.0 - smoothstep(20.0, 55.0, dist);
            if (wallFactor > 0.05 && mortarFade > 0.001) {
                float brickH = 0.28;
                float brickY = mod(v_worldPos.y, brickH) / brickH;
                float mortar = smoothstep(0.04, 0.08, brickY) * (1.0 - smoothstep(0.92, 0.96, brickY));
                light *= mix(1.0, 0.78 + 0.22 * mortar, wallFactor * mortarFade);
            }

            float studHighlight = 0.0;
            if (u_mobile > 0.5 && u_mobile < 1.5 && n.y > 0.7 && v_studs > 0.5) {
                float studFade = 1.0 - smoothstep(10.0, 24.0, dist);
                if (studFade > 0.001) {
                    vec2 c = fract(v_localXZ / u_studPitch) - 0.5;
                    float d = length(c);
                    vec2 sunXZ = normalize(sun.xz + vec2(0.0001, 0.0));
                    float studTop = 1.0 - smoothstep(0.26, 0.31, d);
                    float studShadow = (1.0 - smoothstep(0.26, 0.34, length(c + sunXZ * 0.14))) * (1.0 - studTop);
                    float studRim = smoothstep(0.18, 0.29, d) * studTop * max(0.0, dot(c / max(d, 0.001), sunXZ));
                    light *= 1.0 - 0.22 * studShadow * studFade;
                    light *= 1.0 - 0.14 * smoothstep(0.25, 0.3, d) * (1.0 - smoothstep(0.3, 0.35, d)) * studFade;
                    studHighlight = studTop * (0.04 + 0.14 * studRim) * studFade;
                }
            }

            float tileFade = 1.0 - smoothstep(u_studPitch * 32.0, u_studPitch * 90.0, dist);
            if (upward > 0.5 && v_studs < 0.5 && tileFade > 0.001) {
                vec2 studCoord = v_localXZ / u_studPitch;
                float row = floor(studCoord.y);
                float offsetX = mod(row, 2.0);
                vec2 tileCoord = vec2((studCoord.x + offsetX) * 0.5, studCoord.y);
                vec2 tileId = floor(tileCoord);
                vec2 f = fract(tileCoord);
                float seamX = smoothstep(0.0, 0.04, f.x) * (1.0 - smoothstep(0.96, 1.0, f.x));
                float seamY = smoothstep(0.0, 0.05, f.y) * (1.0 - smoothstep(0.95, 1.0, f.y));
                float seam = min(seamX, seamY);
                float shade = 0.96 + 0.08 * fract(sin(dot(tileId, vec2(12.9898, 78.233))) * 43758.5453);
                float tileFactor = upward * (1.0 - v_studs) * tileFade;
                light *= mix(1.0, shade * (0.76 + 0.24 * seam), tileFactor);
            }

            vec3 viewDir = toEye / max(dist, 0.001);
            float hemi = clamp(n.y * 0.5 + 0.5, 0.0, 1.0);
            vec3 amb = mix(u_groundAmbient, u_skyAmbient, hemi) * 0.44;
            float diff = max(dot(n, sun), 0.0) * 0.72;
            vec3 halfDir = normalize(sun + viewDir);
            float ndoth = max(dot(n, halfDir), 0.0);
            float n2 = ndoth * ndoth;
            float n4 = n2 * n2;
            float n8 = n4 * n4;
            float n16 = n8 * n8;
            float n32 = n16 * n16;
            float n64 = n32 * n32;
            float n96 = n64 * n32;
            float spec = n96 * 0.35 + n16 * 0.15;
            vec3 lit = col * (amb + vec3(0.32 + diff)) * light + vec3(spec + studHighlight);

            float f1 = 1.0 - max(dot(n, viewDir), 0.0);
            float f2 = f1 * f1;
            float fresnel = u_gloss * f2 * f2;
            lit = mix(lit, u_skyAmbient, clamp(fresnel, 0.0, 0.6));

            gl_FragColor = vec4(mix(lit, u_fogColor, fog), 1.0);
        }
    |]


islandVertexShader : WebGL.Shader IslandVertex IslandUniforms IslandVaryings
islandVertexShader =
    [glsl|
        precision mediump float;
        attribute vec3 position;
        attribute vec3 normal;
        attribute vec3 color;
        attribute float studs;
        uniform mat4 u_model;
        uniform mat4 u_view;
        uniform mat4 u_perspective;
        uniform vec3 u_tint;
        uniform vec3 u_eyePos;
        uniform float u_curvature;
        varying vec3 v_worldPos;
        varying vec2 v_localXZ;
        varying vec3 v_normal;
        varying vec3 v_color;
        varying float v_studs;

        void main () {
            vec4 world = u_model * vec4(position, 1.0);
            vec2 d = world.xz - u_eyePos.xz;
            world.y += dot(d, d) * u_curvature;
            v_worldPos = world.xyz;
            v_localXZ = position.xz;
            v_normal = normal;
            v_color = color * u_tint;
            v_studs = studs;
            gl_Position = u_perspective * u_view * world;
        }
    |]



-- SKY


{-| The shared brick sky: a sun disc of yellow bricks and clouds of white
bricks drifting along the horizon, under a sky that greys over in a storm.
-}
skyEntity : Ctx -> WebGL.Entity
skyEntity ctx =
    BrickLook.skyEntity
        { viewProjection = Mat4.mul ctx.perspective ctx.view
        , eye = ctx.eye
        , zenith = Vec3.add (mixV ctx.palette.zenith (vec3 0.2 0.23 0.28) ctx.gloom) (Vec3.scale (0.75 * ctx.flash) (vec3 1 1 1))
        , horizon = horizonColour ctx
        , sunDir = sunDir
        , time = ctx.time
        }


{-| The camera, sun and fog for the brick-built props (`Game.BrickProps`).
-}
propView : Ctx -> Int -> Int -> BrickProps.View
propView ctx width height =
    { view = ctx.view
    , projection = ctx.perspective
    , eye = ctx.eye
    , sunDir = sunDir
    , fogColor = horizonColour ctx
    , fogNear = fogNear ctx
    , fogFar = fogFar ctx
    , fogMax = 1
    , width = max 1 width
    , height = max 1 height
    }



-- PROPS


{-| Prop vertex: position and normal in model space, flat colour in `color`.
-}
type alias PropVertex =
    { position : Vec3
    , normal : Vec3
    , color : Vec3
    }


type alias PropUniforms =
    { u_model : Mat4
    , u_view : Mat4
    , u_perspective : Mat4
    , u_eyePos : Vec3
    , u_sunDir : Vec3
    , u_tint : Vec3
    , u_gloom : Float
    , u_flash : Float
    , u_fogColor : Vec3
    , u_fogNear : Float
    , u_fogFar : Float
    , u_curvature : Float
    }


{-| Draw a prop mesh with a model matrix. Vertex colours are multiplied by
`tint`; meshes painted white take the tint as their colour.
-}
propEntity : Ctx -> Mat4 -> Vec3 -> WebGL.Mesh PropVertex -> WebGL.Entity
propEntity ctx model tint mesh =
    WebGL.entityWith [ DepthTest.default ]
        propVertexShader
        propFragmentShader
        mesh
        { u_model = model
        , u_view = ctx.view
        , u_perspective = ctx.perspective
        , u_eyePos = ctx.eye
        , u_sunDir = sunDir
        , u_tint = tint
        , u_gloom = ctx.gloom
        , u_flash = ctx.flash
        , u_fogColor = horizonColour ctx
        , u_fogNear = fogNear ctx
        , u_fogFar = fogFar ctx
        , u_curvature = ctx.curvature
        }


propVertexShader : WebGL.Shader PropVertex PropUniforms { v_worldPos : Vec3, v_normal : Vec3, v_color : Vec3 }
propVertexShader =
    [glsl|
        precision mediump float;
        attribute vec3 position;
        attribute vec3 normal;
        attribute vec3 color;
        uniform mat4 u_model;
        uniform mat4 u_view;
        uniform mat4 u_perspective;
        uniform vec3 u_tint;
        uniform vec3 u_eyePos;
        uniform float u_curvature;
        varying vec3 v_worldPos;
        varying vec3 v_normal;
        varying vec3 v_color;

        void main () {
            vec4 world = u_model * vec4(position, 1.0);
            vec2 d = world.xz - u_eyePos.xz;
            world.y += dot(d, d) * u_curvature;
            v_worldPos = world.xyz;
            v_normal = (u_model * vec4(normal, 0.0)).xyz;
            v_color = color * u_tint;
            gl_Position = u_perspective * u_view * world;
        }
    |]


propFragmentShader : WebGL.Shader {} PropUniforms { v_worldPos : Vec3, v_normal : Vec3, v_color : Vec3 }
propFragmentShader =
    [glsl|
        precision mediump float;
        uniform vec3 u_eyePos;
        uniform vec3 u_sunDir;
        uniform float u_gloom;
        uniform float u_flash;
        uniform vec3 u_fogColor;
        uniform float u_fogNear;
        uniform float u_fogFar;
        varying vec3 v_worldPos;
        varying vec3 v_normal;
        varying vec3 v_color;

        void main () {
            vec3 toEye = u_eyePos - v_worldPos;
            float dist = length(toEye);
            // The same fog as the sea and the brick-built props.
            float fog = smoothstep(u_fogNear, u_fogFar, dist);
            if (fog >= 0.999) {
                gl_FragColor = vec4(u_fogColor, 1.0);
                return;
            }
            vec3 V = toEye / max(dist, 0.001);
            vec3 N = normalize(v_normal);
            // Light whichever side faces the viewer, so mesh winding never matters.
            if (dot(N, V) < 0.0) { N = -N; }
            vec3 L = normalize(u_sunDir);
            float diff = max(0.0, dot(N, L)) * (1.0 - 0.7 * u_gloom);
            vec3 H = normalize(L + V);
            float h1 = max(0.0, dot(N, H));
            float h2 = h1 * h1;
            float h4 = h2 * h2;
            float h8 = h4 * h4;
            float h16 = h8 * h8;
            float h32 = h16 * h16;
            float spec = h32 * 0.25 * (1.0 - u_gloom);
            vec3 col = v_color * (0.55 - 0.15 * u_gloom + 0.55 * diff + 0.6 * u_flash) + vec3(spec);
            gl_FragColor = vec4(mix(col, u_fogColor, fog), 1.0);
        }
    |]
