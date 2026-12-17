namespace Tambour.Tests

open System
open System.IO
open Avalonia
open Avalonia.Headless

/// Where the tests unpack bundles: a directory of this run's own, not the user's cache.
module TestPaths =
    let useScratchCache () =
        if isNull Tambour.Bundle.Root then
            Tambour.Bundle.Root <- Path.Combine(Path.GetTempPath(), $"tambour-tests-{Environment.ProcessId}", "open")

type TestApp =
    static member BuildAvaloniaApp() =
        // A window a test closes with unsaved work closes without it: no one is there to answer
        // the dialog. A test of the question answers it on its window.
        Tambour.App.AnswerUnsaved <- Some Tambour.Discard
        TestPaths.useScratchCache ()

        AppBuilder
            .Configure<Tambour.App>()
            // The app's UI font, as `App.builder` registers it, so a captured frame is the app's.
            .WithInterFont()
            .UseSkia()
            .UseHeadless(AvaloniaHeadlessPlatformOptions(UseHeadlessDrawing = false))

/// The keys the tests press are Tambour's own, as they were written against; a test of PyCharm's
/// keymap, the app's default, chooses it itself. Set before each test, since a test of the
/// preferences leaves the defaults in force.
[<AttributeUsage(AttributeTargets.Assembly ||| AttributeTargets.Class ||| AttributeTargets.Method)>]
type TambourKeysAttribute() =
    inherit Xunit.v3.BeforeAfterTestAttribute()

    override _.Before(_, _) =
        Tambour.Preferences.Live.Current <- { Tambour.Preferences.Live.Current with Keymap = Tambour.Preferences.TambourKeys }

[<assembly: AvaloniaTestApplication(typeof<TestApp>)>]
[<assembly: TambourKeys>]
do ()
