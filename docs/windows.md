# Ametsuchi on Windows

Extract the entire Windows x64 ZIP on Windows 10 or 11. Double-click
`harbour.html` to explore the included Harbour world in your browser. The
review is a self-contained HTML file and works offline. Open `yard.html`
to [move a crate with footprints](trails.md) and watch the grass recover.
Open `arcade.html` to compare [arch subdivisions and tree shapes](arcade.md).
Keep `arcade-data.js` next to it for offline use.

To review an edited world, open PowerShell in the extracted folder. This
creates `my-harbour.html` from the included JSON and opens it.

~~~powershell
.\ametsuchi.exe review .\examples\harbour.json .\my-harbour.html
Invoke-Item -LiteralPath .\my-harbour.html
~~~

Each review command writes a new file. Keep `libgmp-10.dll` next to
`ametsuchi.exe`. The review template is compiled into the CLI. The ZIP
also includes the editable source at `studio/review.html`. Rebuild the
executable to use a changed template.

## Build the Windows ZIP

Use x64 PowerShell 7.4 or later, the official GHC 9.14.1 Windows x64
distribution, cabal-install 3.18.2.0, and `tar.exe` with Zstandard support.
Make `ghc.exe` and `cabal.exe` available on PATH, then run this in the
Ametsuchi source directory. [GHC 9.14.1](https://downloads.haskell.org/ghc/9.14.1/) ·
[cabal-install 3.18.2.0](https://downloads.haskell.org/cabal/cabal-install-3.18.2.0/)

~~~powershell
.\tools\windows\Package.ps1
~~~

The script downloads two pinned MSYS2 archives into `.work/packaging`
and verifies their SHA-256 digests. For an offline build, supply the
archives with `-GmpBinaryArchive` and `-GmpSourceArchive`. Their filenames,
URLs, and hashes are in [runtime.json](../licenses/windows/runtime.json).

The packager builds the CLI in a separate Cabal directory, audits the
executable's GNU MP imports and both binaries' PE dependencies, and
runs the staged CLI with a Windows-only PATH to generate `harbour.html`.
It writes `dist/Ametsuchi-Windows-x64.zip` and its `.sha256` file.
`-OutputDirectory` changes their destination. Inside the ZIP,
`BUILD-INFO.json` records the compiler, source revision when available,
Haskell dependency closure, binary hashes, and PE imports.

The packager links GNU MP through the replaceable DLL beside the
executable. For the corresponding source, license notices, and DLL
replacement instructions, see [Third-party notices](../licenses/README.md).
