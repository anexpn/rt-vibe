{-# LANGUAGE RecordWildCards #-}

module RayTracer
    ( Vec3(..)
    , Color
    , Ray(..)
    , Camera(..)
    , Sphere(..)
    , Material(..)
    , HitRecord(..)
    , Scene(..)
    , renderScene
    , mkCamera
    , mkSphere
    , lambertian
    , metal
    , glass
    , normalize
    , rayDirection
    , (*.)
    ) where

import System.Random
import Control.Monad (replicateM)

-- Vector and Color types
data Vec3 = Vec3 !Double !Double !Double deriving (Show, Eq)

type Color = Vec3

-- Vector operations
instance Num Vec3 where
    (Vec3 x1 y1 z1) + (Vec3 x2 y2 z2) = Vec3 (x1 + x2) (y1 + y2) (z1 + z2)
    (Vec3 x1 y1 z1) - (Vec3 x2 y2 z2) = Vec3 (x1 - x2) (y1 - y2) (z1 - z2)
    (Vec3 x1 y1 z1) * (Vec3 x2 y2 z2) = Vec3 (x1 * x2) (y1 * y2) (z1 * z2)
    abs (Vec3 x y z) = Vec3 (abs x) (abs y) (abs z)
    signum (Vec3 x y z) = Vec3 (signum x) (signum y) (signum z)
    fromInteger n = let n' = fromInteger n in Vec3 n' n' n'

(*.) :: Double -> Vec3 -> Vec3
k *. (Vec3 x y z) = Vec3 (k * x) (k * y) (k * z)

(.*) :: Vec3 -> Double -> Vec3
(Vec3 x y z) .* k = Vec3 (x * k) (y * k) (z * k)

(/.) :: Vec3 -> Double -> Vec3
(Vec3 x y z) /. k = Vec3 (x / k) (y / k) (z / k)

dot :: Vec3 -> Vec3 -> Double
dot (Vec3 x1 y1 z1) (Vec3 x2 y2 z2) = x1 * x2 + y1 * y2 + z1 * z2

cross :: Vec3 -> Vec3 -> Vec3
cross (Vec3 x1 y1 z1) (Vec3 x2 y2 z2) = Vec3 (y1 * z2 - z1 * y2) (z1 * x2 - x1 * z2) (x1 * y2 - y1 * x2)

lengthSquared :: Vec3 -> Double
lengthSquared v = dot v v

vlength :: Vec3 -> Double
vlength = sqrt . lengthSquared

normalize :: Vec3 -> Vec3
normalize v = v /. vlength v

reflect :: Vec3 -> Vec3 -> Vec3
reflect v n = v - (2 * dot v n) *. n

refract :: Vec3 -> Vec3 -> Double -> Maybe Vec3
refract uv n etaiOverEtat =
    let cosTheta = min (dot (negateV uv) n) 1.0
        rOutPerp = etaiOverEtat *. (uv + cosTheta *. n)
        rOutParallel = (-sqrt (abs (1.0 - lengthSquared rOutPerp))) *. n
    in if lengthSquared rOutPerp > 1.0
       then Nothing
       else Just (rOutPerp + rOutParallel)

negateV :: Vec3 -> Vec3
negateV (Vec3 x y z) = Vec3 (-x) (-y) (-z)

-- Ray
data Ray = Ray
    { rayOrigin :: !Vec3
    , rayDirection :: !Vec3
    } deriving (Show)

rayAt :: Ray -> Double -> Vec3
rayAt (Ray origin direction) t = origin + t *. direction

-- Camera
data Camera = Camera
    { camOrigin :: !Vec3
    , camLowerLeft :: !Vec3
    , camHorizontal :: !Vec3
    , camVertical :: !Vec3
    , camU :: !Vec3
    , camV :: !Vec3
    , camW :: !Vec3
    , camLensRadius :: !Double
    } deriving (Show)

mkCamera :: Vec3 -> Vec3 -> Vec3 -> Double -> Double -> Double -> Double -> Camera
mkCamera lookFrom lookAt vup vfov aspectRatio aperture focusDist =
    let theta = vfov * pi / 180.0
        h = tan (theta / 2.0)
        viewportHeight = 2.0 * h
        viewportWidth = aspectRatio * viewportHeight

        w = normalize (lookFrom - lookAt)
        u = normalize (cross vup w)
        v = cross w u

        origin = lookFrom
        horizontal = (focusDist * viewportWidth) *. u
        vertical = (focusDist * viewportHeight) *. v
        lowerLeft = origin - horizontal /. 2 - vertical /. 2 - focusDist *. w

        lensRadius = aperture / 2.0
    in Camera origin lowerLeft horizontal vertical u v w lensRadius

getRay :: Camera -> Double -> Double -> StdGen -> (Ray, StdGen)
getRay Camera{..} s t gen =
    let (rd, gen') = randomInUnitDisk gen
        offset = camLensRadius *. ((fst3 rd *. camU) + (snd3 rd *. camV))
        origin = camOrigin + offset
        direction = camLowerLeft + s *. camHorizontal + t *. camVertical - camOrigin - offset
    in (Ray origin direction, gen')
  where
    fst3 (Vec3 x _ _) = x
    snd3 (Vec3 _ y _) = y

randomInUnitDisk :: StdGen -> (Vec3, StdGen)
randomInUnitDisk gen =
    let (x, gen1) = randomR (-1, 1) gen
        (y, gen2) = randomR (-1, 1) gen1
        p = Vec3 x y 0
    in if lengthSquared p < 1
       then (p, gen2)
       else randomInUnitDisk gen2

-- Materials
data Material
    = Lambertian !Color
    | Metal !Color !Double  -- color and fuzziness
    | Glass !Double         -- index of refraction
    deriving (Show)

lambertian :: Color -> Material
lambertian = Lambertian

metal :: Color -> Double -> Material
metal c f = Metal c (min f 1.0)

glass :: Double -> Material
glass = Glass

-- Sphere
data Sphere = Sphere
    { sphereCenter :: !Vec3
    , sphereRadius :: !Double
    , sphereMaterial :: !Material
    } deriving (Show)

mkSphere :: Vec3 -> Double -> Material -> Sphere
mkSphere = Sphere

-- Hit record
data HitRecord = HitRecord
    { hitPoint :: !Vec3
    , hitNormal :: !Vec3
    , hitT :: !Double
    , hitFrontFace :: !Bool
    , hitMaterial :: !Material
    } deriving (Show)

-- Sphere intersection
hitSphere :: Sphere -> Ray -> Double -> Double -> Maybe HitRecord
hitSphere (Sphere center radius mat) ray tMin tMax =
    let oc = rayOrigin ray - center
        a = lengthSquared (rayDirection ray)
        halfB = dot oc (rayDirection ray)
        c = lengthSquared oc - radius * radius
        discriminant = halfB * halfB - a * c
    in if discriminant < 0
       then Nothing
       else let sqrtd = sqrt discriminant
                root1 = (-halfB - sqrtd) / a
                root2 = (-halfB + sqrtd) / a
                findRoot r = if r < tMin || r > tMax
                            then Nothing
                            else let p = rayAt ray r
                                     outwardNormal = (p - center) /. radius
                                     frontFace = dot (rayDirection ray) outwardNormal < 0
                                     normal = if frontFace then outwardNormal else negateV outwardNormal
                                 in Just $ HitRecord p normal r frontFace mat
            in case findRoot root1 of
                Just hr -> Just hr
                Nothing -> findRoot root2

-- Scene
data Scene = Scene
    { sceneSpheres :: ![Sphere]
    , sceneLight :: !Vec3
    , sceneBackground :: Ray -> Color
    }

hitScene :: Scene -> Ray -> Double -> Double -> Maybe HitRecord
hitScene scene ray tMin tMax = go (sceneSpheres scene) Nothing tMax
  where
    go [] closest _ = closest
    go (s:ss) closest currentMax =
        case hitSphere s ray tMin currentMax of
            Nothing -> go ss closest currentMax
            Just hit -> go ss (Just hit) (hitT hit)

-- Random helper functions
randomDouble :: StdGen -> (Double, StdGen)
randomDouble = randomR (0, 1)

randomVec3 :: StdGen -> (Vec3, StdGen)
randomVec3 gen =
    let (x, gen1) = randomDouble gen
        (y, gen2) = randomDouble gen1
        (z, gen3) = randomDouble gen2
    in (Vec3 x y z, gen3)

randomVec3Range :: Double -> Double -> StdGen -> (Vec3, StdGen)
randomVec3Range minV maxV gen =
    let (x, gen1) = randomR (minV, maxV) gen
        (y, gen2) = randomR (minV, maxV) gen1
        (z, gen3) = randomR (minV, maxV) gen2
    in (Vec3 x y z, gen3)

randomInUnitSphere :: StdGen -> (Vec3, StdGen)
randomInUnitSphere gen =
    let (p, gen') = randomVec3Range (-1) 1 gen
    in if lengthSquared p < 1
       then (p, gen')
       else randomInUnitSphere gen'

randomUnitVector :: StdGen -> (Vec3, StdGen)
randomUnitVector gen =
    let (v, gen') = randomInUnitSphere gen
    in (normalize v, gen')

-- Schlick's approximation for reflectance
schlick :: Double -> Double -> Double
schlick cosine refIdx =
    let r0 = ((1 - refIdx) / (1 + refIdx)) ^ (2 :: Int)
    in r0 + (1 - r0) * (1 - cosine) ^ (5 :: Int)

-- Scatter function for materials
scatter :: Material -> Ray -> HitRecord -> StdGen -> Maybe (Color, Ray, StdGen)
scatter (Lambertian albedo) _ hit gen =
    let (randomVec, gen') = randomUnitVector gen
        scatterDir = hitNormal hit + randomVec
        -- Catch degenerate scatter direction
        scatterDir' = if nearZero scatterDir then hitNormal hit else scatterDir
        scattered = Ray (hitPoint hit) scatterDir'
    in Just (albedo, scattered, gen')

scatter (Metal albedo fuzz) rayIn hit gen =
    let reflected = reflect (normalize $ rayDirection rayIn) (hitNormal hit)
        (randomVec, gen') = randomInUnitSphere gen
        scattered = Ray (hitPoint hit) (reflected + fuzz *. randomVec)
    in if dot (rayDirection scattered) (hitNormal hit) > 0
       then Just (albedo, scattered, gen')
       else Nothing

scatter (Glass ir) rayIn hit gen =
    let attenuation = Vec3 1.0 1.0 1.0
        refractionRatio = if hitFrontFace hit then 1.0 / ir else ir
        unitDirection = normalize (rayDirection rayIn)
        cosTheta = min (dot (negateV unitDirection) (hitNormal hit)) 1.0
        sinTheta = sqrt (1.0 - cosTheta * cosTheta)
        cannotRefract = refractionRatio * sinTheta > 1.0
        (r, gen') = randomDouble gen
        direction = if cannotRefract || schlick cosTheta refractionRatio > r
                    then reflect unitDirection (hitNormal hit)
                    else case refract unitDirection (hitNormal hit) refractionRatio of
                          Just refracted -> refracted
                          Nothing -> reflect unitDirection (hitNormal hit)
        scattered = Ray (hitPoint hit) direction
    in Just (attenuation, scattered, gen')

nearZero :: Vec3 -> Bool
nearZero (Vec3 x y z) = abs x < 1e-8 && abs y < 1e-8 && abs z < 1e-8

-- Ray color computation
rayColor :: Scene -> Ray -> Int -> StdGen -> (Color, StdGen)
rayColor scene ray depth gen
    | depth <= 0 = (Vec3 0 0 0, gen)
    | otherwise =
        case hitScene scene ray 0.001 (1/0) of
            Just hit ->
                case scatter (hitMaterial hit) ray hit gen of
                    Just (attenuation, scattered, gen') ->
                        let (color, gen'') = rayColor scene scattered (depth - 1) gen'
                        in (attenuation * color, gen'')
                    Nothing -> (Vec3 0 0 0, gen)
            Nothing -> (sceneBackground scene ray, gen)

-- Render scene
renderScene :: Int -> Int -> Int -> Int -> Camera -> Scene -> StdGen -> [Color]
renderScene width height samplesPerPixel maxDepth camera scene gen =
    let pixels = [(i, j) | j <- [height-1, height-2 .. 0], i <- [0 .. width-1]]
        (colors, _) = foldl renderPixel ([], gen) pixels
    in reverse colors
  where
    renderPixel (acc, g) (i, j) =
        let (color, g') = renderPixelSamples samplesPerPixel i j g (Vec3 0 0 0)
            finalColor = color /. fromIntegral samplesPerPixel
        in (finalColor : acc, g')

    renderPixelSamples 0 _ _ g colorAcc = (colorAcc, g)
    renderPixelSamples n i j g colorAcc =
        let (r1, g1) = randomDouble g
            (r2, g2) = randomDouble g1
            u = (fromIntegral i + r1) / fromIntegral (width - 1)
            v = (fromIntegral j + r2) / fromIntegral (height - 1)
            (ray, g3) = getRay camera u v g2
            (pixelColor, g4) = rayColor scene ray maxDepth g3
        in renderPixelSamples (n - 1) i j g4 (colorAcc + pixelColor)
