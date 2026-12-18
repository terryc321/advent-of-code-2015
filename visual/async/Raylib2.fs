// this version has zoom -in capability and task cancellation capability


#r "nuget: Raylib-cs"
open System.Runtime.InteropServices
open System.Threading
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

let width, height = 1920, 1080
let texWidth, texHeight = width, height

// Pin the pixel array in memory so Raylib can read its pointer safely
let pixels = Array.create (width * height) Color.Black
// let pinnedHandle = GCHandle.Alloc(pixels, GCHandleType.Pinned)
// let pixelPtr = pinnedHandle.AddrOfPinnedObject()

let mutable isDirty = false
let mutable isDone = false
let maxIter = 800

// Viewport state in the complex plane
let mutable centerX = -0.75
let mutable centerY = 0.0
let mutable scale = 2.4

// Active cancellation token source
let mutable cts = new CancellationTokenSource()



// 1. Mandelbrot math parameterized by center and scale
let mandelbrotColor (centerX: float) (centerY: float) (scale: float) (px: int) (py: int) =
    let aspect = float texWidth / float texHeight
    let x0 = centerX + (float px / float texWidth - 0.5) * scale * aspect
    let y0 = centerY + (float py / float texHeight - 0.5) * scale

    let mutable x = 0.0
    let mutable y = 0.0
    let mutable iter = 0

    while (x * x + y * y <= 4.0) && (iter < maxIter) do
        let xTemp = x * x - y * y + x0
        y <- 2.0 * x * y + y0
        x <- xTemp
        iter <- iter + 1

    if iter = maxIter then
        Color.Black
    else
        let hue = float32 (iter % 256) / 256.0f * 360.0f
        Raylib.ColorFromHSV(hue, 0.85f, 0.95f)


// 2. Cancel existing work and start a new parallel render
let triggerRender () =
    cts.Cancel()
    cts.Dispose()
    cts <- new CancellationTokenSource()
    let token = cts.Token

    // Snapshot current view parameters for this task
    let cx, cy, sc = centerX, centerY, scale
    isDone <- false

    Task.Run((fun () ->
        let parallelOpts = ParallelOptions(CancellationToken = token)
        try
            Parallel.For(0, texHeight, parallelOpts, fun y ->
                let rowOffset = y * texWidth
                for x in 0 .. texWidth - 1 do
                    pixels.[rowOffset + x] <- mandelbrotColor cx cy sc x y
                isDirty <- true
            ) |> ignore

            if not token.IsCancellationRequested then
                isDone <- true
        with
        | :? OperationCanceledException ->
            // Expected when user clicks again before render finishes
            ()
    ), token) |> ignore


// Helper: convert screen click to complex coordinates and zoom
let zoomAtMouse (zoomFactor: float) =
    let mouse = Raylib.GetMousePosition()
    let screenW = float (Raylib.GetScreenWidth())
    let screenH = float (Raylib.GetScreenHeight())
    let aspect = float texWidth / float texHeight

    // Normalized position [-0.5 .. +0.5]
    let normX = (float mouse.X / screenW) - 0.5
    let normY = (float mouse.Y / screenH) - 0.5

    // Move center to clicked complex coordinate and adjust scale
    centerX <- centerX + normX * scale * aspect
    centerY <- centerY + normY * scale
    scale <- scale * zoomFactor
    triggerRender ()

// configs - we OR flags together
Raylib.SetConfigFlags(ConfigFlags.ResizableWindow ||| ConfigFlags.HighDpiWindow)

//Raylib.SetConfigFlags(ConfigFlags.ResizableWindow)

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
triggerRender ()


// loop endless until we close the window 
// we can close the window by pressing the escape key
while not (Raylib.WindowShouldClose() = CBool true || shouldClose) do
    // 
    let dt = Raylib.GetFrameTime()

    if Raylib.IsMouseButtonPressed(MouseButton.Left) = CBool true then
            zoomAtMouse 0.5 // Zoom in 2x
    elif Raylib.IsMouseButtonPressed(MouseButton.Right) = CBool true then
            zoomAtMouse 2.0 // Zoom out 2x
    elif Raylib.IsKeyPressed(KeyboardKey.R) = CBool true then
            centerX <- -0.75
            centerY <- 0.0
            scale <- 2.4
            triggerRender ()

      // Add inside your main loop's input section:
    let step = 0.2 * scale
    let aspect = float texWidth / float texHeight

    if Raylib.IsKeyPressed(KeyboardKey.Left) = CBool true  then
        centerX <- centerX - step * aspect
        triggerRender ()
    elif Raylib.IsKeyPressed(KeyboardKey.Right)= CBool true  then
        centerX <- centerX + step * aspect
        triggerRender ()
    elif Raylib.IsKeyPressed(KeyboardKey.Up) = CBool true then
        centerY <- centerY - step
        triggerRender ()
    elif Raylib.IsKeyPressed(KeyboardKey.Down) = CBool true then
        centerY <- centerY + step
        triggerRender ()

    // Zoom in (+ / = or Numpad +)
    if Raylib.IsKeyPressed(KeyboardKey.Equal) || Raylib.IsKeyPressed(KeyboardKey.KpAdd) then
        scale <- scale * 0.5
        triggerRender ()

    // Zoom out (- / _ or Numpad -)
    elif Raylib.IsKeyPressed(KeyboardKey.Minus) || Raylib.IsKeyPressed(KeyboardKey.KpSubtract) then
        scale <- scale * 2.0
        triggerRender ()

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
    
    let aspect = float texWidth / float texHeight
    let halfW = (scale * aspect) * 0.5
    let halfH = scale * 0.5

    let minX = centerX - halfW
    let maxX = centerX + halfW
    let minY = centerY - halfH
    let maxY = centerY + halfH
    let zoomLevel = 2.4 / scale // 1.0x at default view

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

    let screenH = Raylib.GetScreenHeight()
    let boxHeight = 105
    let margin = 10
    let boxY = screenH - boxHeight - margin

    // Semi-transparent backdrop anchored to the bottom-left
    Raylib.DrawRectangle(margin, boxY, 410, boxHeight, Color(0, 0, 0, 170))

    // Draw text relative to boxY so every line stays aligned
    let status = if isDone then "Ready" else "Rendering..."
    Raylib.DrawText($"Center: ({centerX:G8}, {centerY:G8})", margin + 10, boxY + 8, 20, Color.White)
    Raylib.DrawText($"X Bounds: [{minX:G6} .. {maxX:G6}]", margin + 10, boxY + 32, 20, Color.LightGray)
    Raylib.DrawText($"Y Bounds: [{minY:G6} .. {maxY:G6}]", margin + 10, boxY + 56, 20, Color.LightGray)
    Raylib.DrawText($"Zoom: {zoomLevel:F1}x  |  {status}", margin + 10, boxY + 80, 20, Color.Gold)

    Raylib.EndDrawing()

// 5. Cleanup
cts.Cancel()
cts.Dispose()
Raylib.UnloadTexture(tex)
Raylib.CloseWindow()
0

