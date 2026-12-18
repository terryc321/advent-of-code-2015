
#r "nuget: Raylib-cs"
open System.Runtime.InteropServices
open System.Threading.Tasks
open System
open System.IO
open System.Numerics
open Raylib_cs

open System.Xml.Linq

(*

// documentation experiment

let xmlPath = Path.ChangeExtension(typeof<Raylib>.Assembly.Location, ".xml")
if File.Exists(xmlPath) then
    XDocument.Load(xmlPath).Descendants("member")
    //|> Seq.filter (fun x -> x.Attribute("name").Value.Contains("GetFrameTime"))
    |> Seq.iter (printfn "%O")
else
    printfn "No XML doc file bundled with this DLL."

// documentation location 
printfn "Assembly path: %s" typeof<Raylib>.Assembly.Location

typeof<Raylib>.GetMethods()
|> Array.filter (fun m -> m.Name.Contains("Frame"))
|> Array.iter (fun m -> printfn "%s : %O" m.Name m.ReturnType);;

typeof<Raylib>.GetMethods()
|> Array.iter (fun m -> printfn "%s : %O" m.Name m.ReturnType);;
*)

(* some long running computation *)

let width, height = 800, 600
// Pin the pixel array in memory so Raylib can read its pointer safely
let pixels = Array.create (width * height) Color.Black
// let pinnedHandle = GCHandle.Alloc(pixels, GCHandleType.Pinned)
// let pixelPtr = pinnedHandle.AddrOfPinnedObject()

let mutable isDirty = false
let mutable isDone = false


let maxIter = 5000

// 1. Mandelbrot math for a single pixel
let mandelbrotColor (px: int) (py: int) =
    // Map pixel coordinates to complex plane: X in [-2.5, 1.0], Y in [-1.2, 1.2]
    let x0 = (float px / float width) * 3.5 - 2.5
    let y0 = (float py / float height) * 2.4 - 1.2

    let mutable x = 0.0
    let mutable y = 0.0
    let mutable iter = 0

    // Escape-time loop: z = z^2 + c until |z|^2 > 4
    while (x * x + y * y <= 4.0) && (iter < maxIter) do
        let xTemp = x * x - y * y + x0
        y <- 2.0 * x * y + y0
        x <- xTemp
        iter <- iter + 1

    if iter = maxIter then
        Color.Black
    else
        // Smooth HSV coloring based on escape iteration
        let hue = float32 (iter % 256) / 256.0f * 360.0f
        Raylib.ColorFromHSV(hue, 0.85f, 0.95f)



// 1. Background computation
let computeMandelbrot () =
    Task.Run(fun () ->
            [| 0 .. height - 1 |]
            |> Array.Parallel.iter (fun y ->
                let rowOffset = y * width
                for x in 0 .. width - 1 do
                    pixels.[rowOffset + x] <- mandelbrotColor x y
                isDirty <- true // Tell main thread new rows are ready
            )
            isDone <- true
        ) |> ignore


(*
Task.Run(fun () ->
        // Parallelize across rows using all CPU cores
        [| 0 .. height - 1 |]
        |> Array.Parallel.iter (fun y ->
            for x in 0 .. width - 1 do
                // ... calculate iterations for (x, y) ...
                let color = if (x + y) % 2 = 0 then Color.DarkBlue else Color.SkyBlue
                pixels.[y * width + x] <- color
            isDirty <- true // Signal main thread to refresh texture
        )
    ) |> ignore
*)





// configs
Raylib.SetConfigFlags(ConfigFlags.ResizableWindow)

// size of window 
Raylib.InitWindow(900, 600, "F# F Sharp for the win !")
// 60 frames per second 
Raylib.SetTargetFPS(60)

(* some image *)
let img = Raylib.GenImageColor(width, height, Color.Black)
let tex = Raylib.LoadTextureFromImage(img)
Raylib.UnloadImage(img)

// is the key down ?
let isDown (key: KeyboardKey) = Raylib.IsKeyDown(key) = CBool true

// rather than slamming down the hammer on CloseWindow we flip a flag instead to indicate
// we wish to smoothly finish what we are doing
let mutable shouldClose = false

Raylib.HideCursor()
Raylib.ShowCursor()

(* start some background task *)
computeMandelbrot ()

// loop endless until we close the window 
// we can close the window by pressing the escape key
while not (Raylib.WindowShouldClose() = CBool true || shouldClose) do
    // 
    let dt = Raylib.GetFrameTime()

    // update texture 
    if isDirty then
        isDirty <- false
        Raylib.UpdateTexture(tex, pixels)

    (if isDown KeyboardKey.Q then shouldClose <- true )
    // let throttle =
    //     (if isDown KeyboardKey.W || isDown KeyboardKey.Up then 1.0f else 0.0f) -
    //     (if isDown KeyboardKey.S || isDown KeyboardKey.Down then 1.0f else 0.0f)
    // 
    // let steer =
    //     (if isDown KeyboardKey.A || isDown KeyboardKey.Left then 1.0f else 0.0f) -
    //     (if isDown KeyboardKey.D || isDown KeyboardKey.Right then 1.0f else 0.0f)
    // 
    // speed <- (speed + throttle * 18.0f * dt) * MathF.Pow(0.25f, dt)
    // if MathF.Abs(speed) > 0.05f then
    //     let turnSign = if speed >= 0.0f then 1.0f else -1.0f
    //     heading <- heading + steer * 2.2f * dt * turnSign
    // 
    // let forward = Vector3(MathF.Sin(heading), 0.0f, MathF.Cos(heading))
    // carPos <- carPos + forward * speed * dt
    // 
    // let camOffset = toWorldOffset (Vector3(0.0f, 3.2f, -6.5f)) heading
    // let cam = Camera3D(
    //     Position = carPos + camOffset,
    //     Target = carPos + forward * 2.0f,
    //     Up = Vector3(0.0f, 1.0f, 0.0f),
    //     FovY = 60.0f,
    //     Projection = CameraProjection.Perspective
    // )
    
    let windowWidth = Raylib.GetScreenWidth()
    let windowHeight = Raylib.GetScreenHeight()
    let windowPosition = Raylib.GetWindowPosition();
    let mousePosition = Raylib.GetMousePosition()
    
    Raylib.BeginDrawing()
    Raylib.ClearBackground(Color.SkyBlue)

    // this may undo everything we worked for -- it will clobber everything
    //Raylib.DrawTexture(tex, 0, 0, Color.White)

    // Draw texture scaled to fit the current window size (even when maximized)
    // remarkably useful to keep a straight texture 
    let src = Rectangle(0.0f, 0.0f, float32 width, float32 height)
    let dst = Rectangle(0.0f, 0.0f, float32 (Raylib.GetScreenWidth()), float32 (Raylib.GetScreenHeight()))
    Raylib.DrawTexturePro(tex, src, dst, System.Numerics.Vector2.Zero, 0.0f, Color.White)



    //Raylib.BeginMode3D(cam)
    //Raylib.DrawPlane(Vector3.Zero, Vector2(120.0f, 120.0f), Color.DarkGray)
    //Raylib.DrawGrid(40, 3.0f)

    // let yawDeg = heading * 180.0f / MathF.PI
    // 
    // // Car body
    // drawRotatedBox carPos (Vector3(1.5f, 0.7f, 2.8f)) yawDeg Color.Red
    // 
    // // Four wheels
    // for w in wheelOffsets do
    //     let wPos = carPos + toWorldOffset w heading
    //     drawRotatedBox wPos (Vector3(0.35f, 0.7f, 0.7f)) yawDeg Color.Black
    // 
    // Raylib.EndMode3D()
    
    Raylib.DrawText("WASD / Arrows: Drive & Steer", 16, 16, 20, Color.White)
    Raylib.DrawText("https://github.com/raylib-cs/raylib-cs/tree/main/Examples",16,32,20, Color.Gray)
    Raylib.DrawText($"window position is ${windowPosition}",16,48,20, Color.Gray)
    Raylib.DrawText($"mouse position is ${mousePosition}",16,64,20, Color.Gray)
    Raylib.DrawText($"window size is  ${windowWidth} by ${windowHeight}",16,82,20, Color.Gray)

    Raylib.DrawRectangle(100, 100, 50, 50, Color.Red)  
    Raylib.DrawRectangle(150, 150, 50, 50, Color.Orange)  
    Raylib.DrawRectangle(200, 200, 50, 50, Color.Green)  
   
    Raylib.DrawRectangleLines(100, 100, 250, 250, Color.Black)
    let cursorBox = Rectangle(mousePosition.X - 25.0f, mousePosition.Y - 25.0f, 50.0f, 50.0f)
    Raylib.DrawRectangleLinesEx(cursorBox, 3.0f, Color.Red)
    Raylib.DrawLine(0, 0, (int)mousePosition.X, (int) mousePosition.Y, Color.Red)

    let points = [| Vector2(10.0f, 10.0f); Vector2(100.0f, 50.0f); Vector2(150.0f, 200.0f) |]
    // DrawLineStrip(points: Vector2[], pointCount: int, color: Color)
    Raylib.DrawLineStrip(points, points.Length, Color.DarkGreen) 

    // DrawCircle(centerX, centerY, radius: float32, color)
    Raylib.DrawCircle(400, 200, 40.0f, Color.Red)

    // DrawCircleLines(centerX, centerY, radius: float32, color)
    Raylib.DrawCircleLines(200, 200, 40.0f, Color.DarkGreen)

    // Create the center point using float32 (notice the 'f' suffix)
    let center = Vector2(200.0f, 150.0f)

    // DrawCircleLinesV(center: Vector2, radius: float32, color)
    Raylib.DrawCircleLinesV(center, 40.0f, Color.DarkGreen) 


    Raylib.EndDrawing()


Raylib.CloseWindow()
