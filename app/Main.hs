module Main where

import RayTracer
import System.Random
import System.IO
import Text.Printf

-- PPM output
writePPM :: FilePath -> Int -> Int -> [Color] -> IO ()
writePPM filename width height colors = do
    withFile filename WriteMode $ \h -> do
        hPutStrLn h "P3"
        hPutStrLn h $ show width ++ " " ++ show height
        hPutStrLn h "255"
        mapM_ (writeColor h) colors
  where
    writeColor h (Vec3 r g b) = do
        let clamp x = max 0 (min 0.999 x)
        let gamma x = sqrt x  -- gamma 2 correction
        let ir = floor (256 * clamp (gamma r)) :: Int
        let ig = floor (256 * clamp (gamma g)) :: Int
        let ib = floor (256 * clamp (gamma b)) :: Int
        hPutStrLn h $ show ir ++ " " ++ show ig ++ " " ++ show ib

-- Scene 1: Three spheres with different materials on a ground sphere
scene1 :: Scene
scene1 = Scene
    { sceneSpheres =
        [ -- Ground sphere
          mkSphere (Vec3 0 (-1000) 0) 1000 (lambertian (Vec3 0.5 0.5 0.5))
        , -- Left sphere - glass
          mkSphere (Vec3 (-1) 1 0) 1.0 (glass 1.5)
        , -- Center sphere - lambertian
          mkSphere (Vec3 0 1 0) 1.0 (lambertian (Vec3 0.1 0.2 0.5))
        , -- Right sphere - metal
          mkSphere (Vec3 1 1 0) 1.0 (metal (Vec3 0.8 0.6 0.2) 0.0)
        ]
    , sceneLight = Vec3 1 1 1
    , sceneBackground = \ray ->
        let (Vec3 _ y _) = normalize (rayDirection ray)
            t = 0.5 * (y + 1.0)
        in (1.0 - t) *. Vec3 1.0 1.0 1.0 + t *. Vec3 0.5 0.7 1.0
    }

-- Scene 2: Random spheres with gradient sky
scene2 :: StdGen -> Scene
scene2 gen = Scene
    { sceneSpheres = groundSphere : randomSpheres
    , sceneLight = Vec3 1 1 1
    , sceneBackground = \ray ->
        let (Vec3 _ y _) = normalize (rayDirection ray)
            t = 0.5 * (y + 1.0)
        in (1.0 - t) *. Vec3 1.0 1.0 1.0 + t *. Vec3 0.5 0.7 1.0
    }
  where
    groundSphere = mkSphere (Vec3 0 (-1000) 0) 1000 (lambertian (Vec3 0.5 0.5 0.5))
    randomSpheres = take 100 $ generateRandomSpheres gen

generateRandomSpheres :: StdGen -> [Sphere]
generateRandomSpheres gen = spheres
  where
    (spheres, _) = foldl generateSphere ([], gen) [1..100]

    generateSphere (acc, g) _ =
        let (x, g1) = randomR (-10, 10) g
            (z, g2) = randomR (-10, 10) g1
            (radius, g3) = randomR (0.1, 0.5) g2
            (r, g4) = randomR (0.0, 1.0) g3
            (gv, g5) = randomR (0.0, 1.0) g4
            (b, g6) = randomR (0.0, 1.0) g5
            (matChoice, g7) = randomR (0.0, 1.0 :: Double) g6

            center = Vec3 x radius z
            color = Vec3 r gv b

            material
                | matChoice < 0.5 = lambertian color
                | matChoice < 0.8 = metal color 0.3
                | otherwise = glass 1.5

            sphere = mkSphere center radius material
        in (sphere : acc, g7)

main :: IO ()
main = do
    putStrLn "RT-Vibe Ray Tracer"
    putStrLn "==================\n"

    -- Image settings for scene 1
    let aspectRatio = 16.0 / 9.0
    let imageWidth1 = 400
    let imageHeight1 = floor (fromIntegral imageWidth1 / aspectRatio :: Double)

    -- Image settings for scene 2
    let imageWidth2 = 800
    let imageHeight2 = 450

    let samplesPerPixel = 100
    let maxDepth = 50

    -- Camera settings for scene 1
    let lookFrom1 = Vec3 13 2 3
    let lookAt1 = Vec3 0 1 0
    let vup = Vec3 0 1 0
    let distToFocus1 = 10.0
    let aperture1 = 0.0  -- 0.0 for sharp image, increase for depth of field
    let fov = 20.0

    let camera1 = mkCamera lookFrom1 lookAt1 vup fov aspectRatio aperture1 distToFocus1

    -- Render Scene 1
    putStrLn $ "Rendering Scene 1 (" ++ show imageWidth1 ++ "x" ++ show imageHeight1 ++ "): Three spheres with different materials..."
    gen1 <- getStdGen
    let colors1 = renderScene imageWidth1 imageHeight1 samplesPerPixel maxDepth camera1 scene1 gen1
    writePPM "scene1.ppm" imageWidth1 imageHeight1 colors1
    putStrLn "Scene 1 saved to scene1.ppm\n"

    -- Camera settings for scene 2
    let lookFrom2 = Vec3 13 2 3
    let lookAt2 = Vec3 0 0 0
    let distToFocus2 = 10.0
    let aperture2 = 0.0  -- 0.0 for sharp image, increase for depth of field

    let camera2 = mkCamera lookFrom2 lookAt2 vup fov aspectRatio aperture2 distToFocus2

    -- Render Scene 2
    putStrLn $ "Rendering Scene 2 (" ++ show imageWidth2 ++ "x" ++ show imageHeight2 ++ "): 100 random spheres with gradient sky..."
    gen2 <- newStdGen
    let scene2Gen = scene2 gen2
    gen3 <- newStdGen
    let colors2 = renderScene imageWidth2 imageHeight2 samplesPerPixel maxDepth camera2 scene2Gen gen3
    writePPM "scene2.ppm" imageWidth2 imageHeight2 colors2
    putStrLn "Scene 2 saved to scene2.ppm\n"

    putStrLn "Done! Check scene1.ppm and scene2.ppm"
