#Requires -Version 7.4
# SPDX-License-Identifier: MIT

[CmdletBinding()]
param(
    [string] $GmpBinaryArchive,
    [string] $GmpSourceArchive,
    [string] $OutputDirectory,
    [ValidateRange(1, 32)] [int] $Jobs = 2
)

$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $true
Set-StrictMode -Version Latest
. (Join-Path $PSScriptRoot 'Inspect-Pe.ps1')

function Get-Sha256([string] $Path) {
    (Get-FileHash -LiteralPath $Path -Algorithm SHA256).Hash.ToLowerInvariant()
}

function Get-VerifiedArchive($Package, [string] $Provided, [string] $Cache) {
    if ($Provided) {
        $path = (Resolve-Path -LiteralPath $Provided).ProviderPath
    } else {
        $path = Join-Path $Cache $Package.file
        if (!(Test-Path -LiteralPath $path -PathType Leaf)) {
            $partial = "$path.download"
            try {
                Invoke-WebRequest -Uri $Package.url -OutFile $partial -TimeoutSec 45
                if ((Get-Sha256 $partial) -ne $Package.sha256) {
                    throw "SHA-256 mismatch for $($Package.url)."
                }
                [IO.File]::Move($partial, $path)
            } finally {
                if ([IO.File]::Exists($partial)) { [IO.File]::Delete($partial) }
            }
        }
    }
    if ((Get-Sha256 $path) -ne $Package.sha256) {
        throw "SHA-256 mismatch for $path."
    }
    $path
}

function Get-HaskellDependencies($Plan, $Executable, $Notices, [string] $NoticeRoot) {
    $byId = @{}
    foreach ($unit in $Plan.'install-plan') { $byId.Add($unit.id, $unit) }

    $pending = [Collections.Generic.Stack[string]]::new()
    $visited = [Collections.Generic.HashSet[string]]::new([StringComparer]::Ordinal)
    $pending.Push($Executable.id)
    while ($pending.Count) {
        $id = $pending.Pop()
        if (!$visited.Add($id)) { continue }
        $unit = $byId[$id]
        if (!$unit) { throw "Cabal did not describe dependency $id." }
        foreach ($dependency in $unit['depends']) { $pending.Push($dependency) }

        if ($unit.'pkg-name' -eq 'ametsuchi') { continue }
        $name = "$($unit.'pkg-name')-$($unit.'pkg-version')"
        $license = "$name.txt"
        if ($unit.type -ne 'pre-existing' -or !$Notices.Contains($name) -or
            !(Test-Path -LiteralPath (Join-Path $NoticeRoot $license) -PathType Leaf)) {
            throw "Review the source and license notices for $id before making a release."
        }
        [ordered] @{
            package = $name
            license = $Notices[$name]
            notice = "licenses/windows/$license"
        }
    }
}

function Write-Zip([string] $Directory, [string] $Destination) {
    $paths = [string[]] @(Get-ChildItem -LiteralPath $Directory -Recurse -File |
        ForEach-Object { [IO.Path]::GetRelativePath($Directory, $_.FullName).Replace('\', '/') })
    [Array]::Sort($paths, [StringComparer]::Ordinal)
    $zip = [IO.Compression.ZipFile]::Open($Destination, 'Create')
    try {
        foreach ($path in $paths) {
            $entry = $zip.CreateEntry($path, 'Optimal')
            $entry.LastWriteTime = [DateTimeOffset] '1980-01-01T00:00:00Z'
            $source = [IO.File]::OpenRead((Join-Path $Directory $path))
            try {
                $stream = $entry.Open()
                try { $source.CopyTo($stream) } finally { $stream.Dispose() }
            } finally {
                $source.Dispose()
            }
        }
    } finally {
        $zip.Dispose()
    }
}

if (!$IsWindows -or [Runtime.InteropServices.RuntimeInformation]::ProcessArchitecture -ne 'X64') {
    throw 'Run the Windows packager from x64 PowerShell on Windows.'
}

$root = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '../..')).ProviderPath
$work = Join-Path $root '.work/packaging'
$notices = Join-Path $root 'licenses/windows'
$runtime = Get-Content -Raw -LiteralPath (Join-Path $notices 'runtime.json') | ConvertFrom-Json -AsHashtable
$haskellNotices = Get-Content -Raw -LiteralPath (Join-Path $notices 'haskell.json') | ConvertFrom-Json -AsHashtable
if (!$OutputDirectory) { $OutputDirectory = Join-Path $root 'dist' }
$destination = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($OutputDirectory)

$ghc = (Get-Command ghc.exe -CommandType Application | Select-Object -First 1).Source
$cabal = (Get-Command cabal.exe -CommandType Application | Select-Object -First 1).Source
$tar = (Get-Command tar.exe -CommandType Application | Select-Object -First 1).Source
$compiler = & $ghc --numeric-version
$target = & $ghc --print-target-platform
$cabalVersion = & $cabal --numeric-version
if ($compiler -ne $runtime.ghc.version -or $target -ne $runtime.ghc.target -or
    $cabalVersion -ne $runtime.cabalVersion) {
    throw "Use GHC $($runtime.ghc.version) ($($runtime.ghc.target)) and Cabal $($runtime.cabalVersion)."
}
if (!((& $ghc --info) -match [regex]::Escape($runtime.ghc.commit))) {
    throw "The compiler does not match the reviewed GHC $compiler build."
}
$compilerLib = & $ghc --print-libdir
$mingw = Join-Path (Split-Path -Parent $compilerLib) 'mingw'
$llvm = Join-Path $mingw 'bin'
$readObj = Join-Path $llvm 'llvm-readobj.exe'
$nm = Join-Path $llvm 'llvm-nm.exe'

$null = [IO.Directory]::CreateDirectory($work)
$lock = [IO.File]::Open((Join-Path $work 'package.lock'), 'OpenOrCreate', 'Write', 'None')
$scratch = Join-Path $work ('stage-' + [guid]::NewGuid().ToString('N'))
try {
    $gmpBinary = Get-VerifiedArchive $runtime.gmp.binary $GmpBinaryArchive $work
    $gmpSource = Get-VerifiedArchive $runtime.gmp.source $GmpSourceArchive $work
    $gmpBuild = Join-Path $work 'gmp'
    $null = [IO.Directory]::CreateDirectory($gmpBuild)
    $dllMember = 'mingw64/bin/libgmp-10.dll'
    $importMember = 'mingw64/lib/libgmp.dll.a'
    & $tar -xf $gmpBinary -C $gmpBuild $dllMember $importMember

    $packagePath = $root.Replace('\', '/')
    $importLibrary = (Join-Path $gmpBuild $importMember).Replace('\', '/')
    # The whole import archive supplies GMP symbols before LLD selects GHC's static GMP members.
    @"
packages: "$packagePath"
active-repositories: :none
write-ghc-environment-files: never
package ametsuchi
  ghc-options: -fobject-determinism -optl-Wl,--no-insert-timestamp -optl-Wl,--whole-archive "-optl$importLibrary" -optl-Wl,--no-whole-archive
"@ | Set-Content -LiteralPath (Join-Path $work 'release.project') -Encoding utf8NoBOM
    @'
remote-repo-cache: .work/packaging/cabal-cache
store-dir: .work/packaging/cabal-store
logs-dir: .work/packaging/cabal-logs
'@ | Set-Content -LiteralPath (Join-Path $work 'cabal.config') -Encoding utf8NoBOM

    $buildArgs = @(
        '--config-file=.work/packaging/cabal.config', 'build', 'exe:ametsuchi', '--offline',
        '--project-file=.work/packaging/release.project', '--builddir=.work/packaging/build',
        "--with-compiler=$ghc", "--jobs=$Jobs", '--prefix=C:/Ametsuchi',
        '--disable-response-files', '--ar-options=--rsp-quoting=posix'
    )
    Push-Location -LiteralPath $root
    try {
        & $cabal @buildArgs | Out-Host
    } finally {
        Pop-Location
    }
    $plan = Get-Content -Raw -LiteralPath (Join-Path $work 'build/cache/plan.json') | ConvertFrom-Json -AsHashtable
    $executable = @($plan.'install-plan' | Where-Object {
        $_.'pkg-name' -eq 'ametsuchi' -and $_.'component-name' -eq 'exe:ametsuchi'
    })
    if ($executable.Count -ne 1 -or !$executable[0].'bin-file') {
        throw 'Expected one exe:ametsuchi binary in the Cabal plan.'
    }
    $executable = $executable[0]
    $haskell = @(Get-HaskellDependencies $plan $executable $haskellNotices $notices | Sort-Object { $_.package })

    $stage = Join-Path $scratch 'package'
    $null = [IO.Directory]::CreateDirectory($stage)
    $exe = Join-Path $stage 'ametsuchi.exe'
    $dll = Join-Path $stage 'libgmp-10.dll'
    Copy-Item -LiteralPath $executable.'bin-file' -Destination $exe
    Copy-Item -LiteralPath (Join-Path $gmpBuild $dllMember) -Destination $dll
    & (Join-Path $llvm 'llvm-strip.exe') --strip-debug $exe
    $exePe = Get-PeReport $readObj $exe
    $dllPe = Get-PeReport $readObj $dll
    $gmpThunks = Test-GmpImportThunks $nm $exe $exePe

    foreach ($file in 'README.md', 'README.ja.md', 'CONTRIBUTING.md', 'LICENSE', 'docs', 'examples', 'licenses') {
        Copy-Item -LiteralPath (Join-Path $root $file) -Destination $stage -Recurse
    }
    $studio = Join-Path $stage 'studio'
    $null = [IO.Directory]::CreateDirectory($studio)
    Copy-Item -LiteralPath (Join-Path $root 'studio/review.html') -Destination $studio
    Copy-Item -LiteralPath (Join-Path $root 'site/yard.html') -Destination $stage
    Copy-Item -LiteralPath (Join-Path $root 'site/arcade.html') -Destination $stage
    Copy-Item -LiteralPath (Join-Path $root 'site/arcade-data.js') -Destination $stage

    $sources = Join-Path $stage 'licenses/sources'
    $null = [IO.Directory]::CreateDirectory($sources)
    Copy-Item -LiteralPath $gmpSource -Destination (Join-Path $sources $runtime.gmp.source.file)
    & $tar -xf $gmpSource -C $scratch 'mingw-w64-gmp/gmp-6.3.0.tar.xz'
    $gmpTarball = Join-Path $scratch 'mingw-w64-gmp/gmp-6.3.0.tar.xz'
    $gmpFiles = @('COPYING', 'COPYINGv2', 'COPYINGv3', 'COPYING.LESSERv3')
    & $tar -xf $gmpTarball -C $scratch ($gmpFiles | ForEach-Object { "gmp-6.3.0/$_" })
    $gmpLicense = Join-Path $stage 'licenses/GNU-MP'
    $null = [IO.Directory]::CreateDirectory($gmpLicense)
    foreach ($name in $gmpFiles) {
        Copy-Item -LiteralPath (Join-Path $scratch "gmp-6.3.0/$name") -Destination $gmpLicense
    }

    $toolchainNotices = Join-Path $stage 'licenses/GHC-toolchain'
    $null = [IO.Directory]::CreateDirectory($toolchainNotices)
    $builtWith = [ordered] @{
        'MinGW-w64-LICENSE.txt' = 'crt/COPYING'
        'MinGW-w64-runtime.txt' = 'crt/COPYING.MinGW-w64-runtime.txt'
        'MinGW-w64-headers.txt' = 'headers/COPYING.MinGW-w64.txt'
        'MinGW-w64-winpthreads.txt' = 'winpthreads/COPYING'
        'LLVM-compiler-rt.txt' = 'compiler-rt/LICENSE'
    }
    foreach ($file in $builtWith.Keys) {
        $original = Join-Path $mingw "share/licenses/$($builtWith[$file])"
        Copy-Item -LiteralPath $original -Destination (Join-Path $toolchainNotices $file)
    }

    # Use only Windows on PATH and verify independence from Cabal data files.
    $previousPath = $env:Path
    $previousDataDir = $env:ametsuchi_datadir
    Push-Location -LiteralPath $stage
    try {
        $env:Path = "$env:SystemRoot\System32;$env:SystemRoot"
        $env:ametsuchi_datadir = Join-Path $scratch 'empty-datadir'
        & $exe review examples/harbour.json harbour.html | Out-Host
        if ((Get-Item -LiteralPath 'harbour.html').Length -eq 0) {
            throw 'The staged CLI produced an empty Harbour review.'
        }
    } finally {
        $env:Path = $previousPath
        $env:ametsuchi_datadir = $previousDataDir
        Pop-Location
    }

    $commit = $null
    $modified = $null
    $git = Get-Command git.exe -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1
    if ($git -and (Test-Path -LiteralPath (Join-Path $root '.git'))) {
        $commit = & $git.Source -C $root rev-parse HEAD
        $modified = [bool] (& $git.Source --no-optional-locks -C $root status --porcelain)
    }
    [ordered] @{
        version = $executable.'pkg-version'
        source = 'https://github.com/M-simplifier/ametsuchi'
        sourceCommit = $commit
        sourceModified = $modified
        compiler = "ghc-$compiler"
        target = $target
        cabal = $cabalVersion
        haskellPackages = $haskell
        binaries = @(
            [ordered] @{
                file = 'ametsuchi.exe'
                sha256 = Get-Sha256 $exe
                imports = @($exePe.Imports.Keys | Sort-Object)
                gmpImportThunks = $gmpThunks
            },
            [ordered] @{
                file = 'libgmp-10.dll'
                sha256 = Get-Sha256 $dll
                imports = @($dllPe.Imports.Keys | Sort-Object)
            }
        )
    } | ConvertTo-Json -Depth 6 | Set-Content -LiteralPath (Join-Path $stage 'BUILD-INFO.json') -Encoding utf8NoBOM

    $zipName = 'Ametsuchi-Windows-x64.zip'
    $pending = Join-Path $scratch $zipName
    Write-Zip $stage $pending
    $digest = Get-Sha256 $pending
    $checksum = "$pending.sha256"
    "$digest  $zipName" | Set-Content -LiteralPath $checksum -Encoding ascii
    $null = [IO.Directory]::CreateDirectory($destination)
    $zip = Join-Path $destination $zipName
    [IO.File]::Move($pending, $zip, $true)
    [IO.File]::Move($checksum, "$zip.sha256", $true)
    [pscustomobject] @{ Zip = $zip; SHA256 = $digest; Bytes = (Get-Item -LiteralPath $zip).Length }
} finally {
    try {
        if ([IO.Directory]::Exists($scratch)) {
            $resolved = Get-Item -LiteralPath $scratch -Force
            $resolvedWork = (Resolve-Path -LiteralPath $work).ProviderPath
            if ($resolved.Parent.FullName -eq $resolvedWork -and
                !$resolved.Attributes.HasFlag([IO.FileAttributes]::ReparsePoint)) {
                Remove-Item -LiteralPath $resolved.FullName -Force -Recurse
            }
        }
    } finally {
        $lock.Dispose()
    }
}
