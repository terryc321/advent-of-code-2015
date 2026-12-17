#r "nuget: Raylib-cs"

open Raylib_cs

let screenWidth = 800
let screenHeight = 600

Raylib.InitWindow(screenWidth, screenHeight, "F# Snake")
Raylib.SetTargetFPS(60)

while not (Raylib.WindowShouldClose() = CBool true) do
    Raylib.BeginDrawing()
    Raylib.ClearBackground(Color.Black)

    // Draw a simple snake segment at (x, y)
    Raylib.DrawRectangle(100, 100, 20, 20, Color.Green)

    Raylib.EndDrawing()

Raylib.CloseWindow()

