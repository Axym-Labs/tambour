/// Telling the OS about `.tambour` files (gate 17 (d), what a test can see of it): on Linux,
/// everything under the data directory given and nothing beside it; the thumbnailer's command
/// writes the figure a bundle keeps, at the size asked.
module Tambour.Tests.AssociationTests

open System.IO
open Tambour
open Xunit

[<Fact>]
let ``the association on Linux writes only under the data directory, naming the app`` () =
    let data = (Directory.CreateTempSubdirectory "tambour-data").FullName
    let exe = "/opt/my apps/tambour"
    Association.linux data exe [| 137uy; 80uy |] false |> ignore

    let written =
        Directory.GetFiles(data, "*", SearchOption.AllDirectories)
        |> Array.map (fun f -> Path.GetRelativePath(data, f).Replace('\\', '/'))
        |> Array.sort

    Assert.Equal<string[]>(Association.linuxFiles |> List.sort |> Array.ofList, written)

    let read (f: string) = File.ReadAllText(Path.Combine(data, f))
    let desktop = read "applications/tambour.desktop"
    Assert.Contains("Exec=\"/opt/my apps/tambour\" %f", desktop)
    Assert.Contains($"MimeType={Bundle.MimeType};", desktop)
    Assert.Contains("Icon=tambour", desktop)
    let mime = read "mime/packages/tambour.xml"
    Assert.Contains($"<glob pattern=\"*{Bundle.Extension}\"/>", mime)
    Assert.Contains($"offset=\"30\" value=\"mimetype{Bundle.MimeType}\"", mime)
    // Taken out of the bundle with what /usr has: GNOME's sandbox sees nothing else.
    let thumbnailer = read "thumbnailers/tambour.thumbnailer"
    Assert.Contains("Exec=sh -c '", thumbnailer)
    Assert.Contains($"unzip -p \"$1\" {Bundle.Thumbnail}", thumbnailer)
    Assert.DoesNotContain(exe, thumbnailer)
    Assert.Equal<byte[]>([| 137uy; 80uy |], File.ReadAllBytes(Path.Combine(data, "icons/hicolor/256x256/mimetypes/application-x-tambour.png")))

/// Written at every start: each file only where it is missing or differs, the executable that
/// started last named.
[<Fact>]
let ``the association is written again only where it differs`` () =
    let data = (Directory.CreateTempSubdirectory "tambour-data").FullName
    let desktop () = File.ReadAllText(Path.Combine(data, "applications/tambour.desktop"))
    Assert.True(Association.linux data "/opt/tambour" [| 1uy |] false)
    Assert.Contains("StartupWMClass=tambour", desktop ())
    let written = File.GetLastWriteTimeUtc(Path.Combine(data, "mime/packages/tambour.xml"))
    Assert.False(Association.linux data "/opt/tambour" [| 1uy |] false)

    Assert.True(Association.linux data "/home/me/tambour.AppImage" [| 2uy |] false)
    Assert.Contains("Exec=\"/home/me/tambour.AppImage\" %f", desktop ())
    Assert.Contains($"MimeType={Bundle.MimeType};", desktop ())
    Assert.Equal<byte[]>([| 2uy |], File.ReadAllBytes(Path.Combine(data, "icons/hicolor/256x256/apps/tambour.png")))
    Assert.Equal(written, File.GetLastWriteTimeUtc(Path.Combine(data, "mime/packages/tambour.xml")))

/// `--register`, for an install not started yet: the same files under `$XDG_DATA_HOME`, without a
/// window, the executable that ran it named.
[<Fact>]
let ``--register writes the association under the data directory without a window`` () =
    if System.OperatingSystem.IsLinux() then
        let data = (Directory.CreateTempSubdirectory "tambour-data").FullName
        let before = System.Environment.GetEnvironmentVariable "XDG_DATA_HOME"
        System.Environment.SetEnvironmentVariable("XDG_DATA_HOME", data)

        try
            Assert.Equal(0, Program.main [| "--register" |])
        finally
            System.Environment.SetEnvironmentVariable("XDG_DATA_HOME", before)

        for f in Association.linuxFiles do
            Assert.True(File.Exists(Path.Combine(data, f)), f)

        let desktop = File.ReadAllText(Path.Combine(data, "applications/tambour.desktop"))
        Assert.Contains($"Exec=\"{Association.executable ()}\" %%f", desktop)
        let icon = File.ReadAllBytes(Path.Combine(data, "icons/hicolor/256x256/apps/tambour.png"))
        Assert.Equal<byte[]>([| 137uy; 80uy; 78uy; 71uy |], icon[..3])
        Assert.Equal<byte[]>(Association.icon (), icon)

[<Fact>]
let ``the thumbnailer writes a bundle's figure at the size asked, and fails on one without`` () =
    TestPaths.useScratchCache ()
    let dir = (Directory.CreateTempSubdirectory "tambour-thumb").FullName
    File.WriteAllText(Path.Combine(dir, "figure.fsx"), "")

    do
        use bitmap = new SkiaSharp.SKBitmap(400, 200)
        bitmap.Erase SkiaSharp.SKColors.SteelBlue
        use data = bitmap.Encode(SkiaSharp.SKEncodedImageFormat.Png, 100)
        File.WriteAllBytes(Path.Combine(dir, Bundle.Thumbnail), data.ToArray())

    let out = (Directory.CreateTempSubdirectory "tambour-thumb-out").FullName
    let file = Path.Combine(out, "thumb.tambour")
    Bundle.pack dir file
    let png = Path.Combine(out, "thumb.png")
    Assert.Equal(0, Program.main [| "--thumbnail"; file; png; "128" |])

    do
        use image = SkiaSharp.SKBitmap.Decode png
        Assert.Equal(128, image.Width)
        Assert.Equal(64, image.Height)

    File.Delete(Path.Combine(dir, Bundle.Thumbnail))
    Bundle.pack dir file
    Assert.Equal(1, Program.main [| "--thumbnail"; file; png |])
