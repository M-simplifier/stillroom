#Requires -Version 7.4
[CmdletBinding()]
param(
    [Parameter(Mandatory)] [string] $WorkDirectory,
    [string] $GameIORoot = (Join-Path $PSScriptRoot '../../../haskell-game-io'),
    [string] $GmpBinaryArchive,
    [string] $GmpSourceArchive,
    [ValidateRange(1, 64)] [int] $Jobs = 2,
    [switch] $SkipRuntimeCheck
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest
. (Join-Path $PSScriptRoot 'Audit.ps1')

function Get-GmpArchive($Package, [string] $Provided) {
    $name = ([Uri] $Package.url).Segments[-1]
    $cached = Join-Path $gameIO ".work/package/$name"
    $archive = Join-Path $work $name
    if ($Provided) {
        $archive = (Resolve-Path -LiteralPath $Provided).ProviderPath
    } elseif (Test-Path -LiteralPath $cached -PathType Leaf) {
        $archive = $cached
    } elseif (-not (Test-Path -LiteralPath $archive -PathType Leaf)) {
        $partial = "$archive.download"
        try {
            Invoke-WebRequest -Uri $Package.url -OutFile $partial -TimeoutSec 45
            if ((Get-Sha256 $partial) -cne $Package.sha256) { throw "GMP checksum mismatch for $name." }
            [IO.File]::Move($partial, $archive)
        } finally {
            if (Test-Path -LiteralPath $partial -PathType Leaf) { Remove-Item -LiteralPath $partial }
        }
    }
    if ((Get-Sha256 $archive) -cne $Package.sha256) { throw "GMP checksum mismatch for $name." }
    $archive
}

function Invoke-RuntimeCheck([string] $Zip, [string] $RunDirectory, [string] $Folder) {
    $verify = Join-Path $RunDirectory 'verify'
    $null = New-Item -ItemType Directory -Path $verify
    $expanded = Join-Path $RunDirectory 'Windows 検証'
    [IO.Compression.ZipFile]::ExtractToDirectory($Zip, $expanded)
    $start = [Diagnostics.ProcessStartInfo]::new((Join-Path $expanded "$Folder/Stillroom.exe"))
    $start.UseShellExecute = $false
    $start.WorkingDirectory = $verify
    $start.ArgumentList.Add('--verify')
    $start.ArgumentList.Add($verify)
    $start.Environment['PATH'] = "$env:SystemRoot\System32;$env:SystemRoot"
    $process = [Diagnostics.Process]::Start($start)
    try {
        if (-not $process.WaitForExit(90000)) {
            $process.Kill()
            throw 'Stillroom --verify timed out.'
        }
        if ($process.ExitCode -ne 0) { throw "Stillroom --verify exited with code $($process.ExitCode). See $verify." }
    } finally {
        $process.Dispose()
    }
    $receipt = Join-Path $verify 'check.txt'
    if (-not (Test-Path -LiteralPath $receipt -PathType Leaf) -or
        (Get-Content -LiteralPath $receipt -Tail 1) -cne 'OK') {
        throw "Stillroom --verify did not finish with OK. See $verify."
    }
    $receipt
}

if (-not $IsWindows -or [Runtime.InteropServices.RuntimeInformation]::ProcessArchitecture -ne 'X64') {
    throw 'Run this script from x64 PowerShell on Windows.'
}
$edition = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..')).ProviderPath
$gameIO = (Resolve-Path -LiteralPath $GameIORoot).ProviderPath
$work = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($WorkDirectory)
if ($work -match '[^\x20-\x7e]') { throw 'Choose an ASCII path for -WorkDirectory. GHC 9.14.1 ships an llvm-ar that fails on these Unicode build paths.' }

# Match a shell invocation even if setup adds both slash spellings of a PATH entry.
function Resolve-Tool([string] $Name) {
    [IO.Path]::GetFullPath((Get-Command $Name -CommandType Application -TotalCount 1).Source)
}
$ghc = Resolve-Tool 'ghc.exe'
$cabal = Resolve-Tool 'cabal.exe'
$tar = Resolve-Tool 'tar.exe'
$compiler = Invoke-Native $ghc @('--numeric-version')
$target = Invoke-Native $ghc @('--print-target-platform')
if ($compiler -ne '9.14.1' -or $target -ne 'x86_64-unknown-mingw32') {
    throw 'Use the GHC 9.14.1 Windows x64 bindist.'
}
$toolchain = Join-Path (Split-Path -Parent (Invoke-Native $ghc @('--print-libdir'))) 'mingw/bin'
$windres = Join-Path $toolchain 'windres.exe'
$inspector = Join-Path $toolchain 'llvm-readobj.exe'
$strip = Join-Path $toolchain 'llvm-strip.exe'
$nm = Join-Path $toolchain 'llvm-nm.exe'

$licenseRoot = Join-Path $gameIO 'licenses/windows'
$gmp = Get-Content -LiteralPath (Join-Path $licenseRoot 'gmp-package.json') -Raw | ConvertFrom-Json
$null = New-Item -ItemType Directory -Force -Path $work
$lock = [IO.File]::Open((Join-Path $work 'package.lock'), 'OpenOrCreate', 'Write', 'None')
try {
    $binaryArchive = Get-GmpArchive $gmp.binary $GmpBinaryArchive
    $sourceArchive = Get-GmpArchive $gmp.source $GmpSourceArchive
    $runtime = Join-Path $work 'msys2'
    $null = New-Item -ItemType Directory -Force -Path $runtime
    $dllMember = 'mingw64/bin/libgmp-10.dll'
    $importMember = 'mingw64/lib/libgmp.dll.a'
    Invoke-Native $tar @('-xf', $binaryArchive, '-C', $runtime, $dllMember, $importMember)
    $importLibrary = (Join-Path $runtime $importMember).Replace('\', '/')

    # Resource changes select a fresh Cabal build, including changes to the icon's bytes.
    $icon = Join-Path $edition 'resources/stillroom.ico'
    $resourceInputs = @((Join-Path $PSScriptRoot 'Stillroom.rc'), (Join-Path $PSScriptRoot 'Stillroom.manifest'), $icon)
    $hashes = ($resourceInputs | ForEach-Object { Get-Sha256 $_ }) + $gmp.binary.sha256
    $linkKey = [Convert]::ToHexString([Security.Cryptography.SHA256]::HashData([Text.Encoding]::ASCII.GetBytes(($hashes -join ':')))).Substring(0, 16).ToLowerInvariant()
    $build = Join-Path $work "build-$linkKey"
    $resources = Join-Path $build 'resources'
    $null = New-Item -ItemType Directory -Force -Path $resources
    Copy-Item -LiteralPath $resourceInputs -Destination $resources
    Push-Location -LiteralPath $resources
    try { Invoke-Native $windres @('-i', 'Stillroom.rc', '-o', 'Stillroom.o', '-O', 'coff') }
    finally { Pop-Location }
    $resourceObject = (Join-Path $resources 'Stillroom.o').Replace('\', '/')

    # Keep the two local packages and optimization level from edition/local.project.
    $project = Join-Path $build 'release.project'
    $config = Join-Path $work 'cabal.config'
    @"
packages: "$($edition.Replace('\', '/'))" "$($gameIO.Replace('\', '/'))"
optimization: 1
active-repositories: :none
write-ghc-environment-files: never
package stillroom
  ghc-options: -fno-embed-manifest -optl-Wl,--whole-archive "-optl$importLibrary" -optl-Wl,--no-whole-archive "-optl$resourceObject"
"@ | Set-Content -LiteralPath $project -Encoding utf8NoBOM
    @"
remote-repo-cache: $(Join-Path $work 'cabal-cache')
store-dir: $(Join-Path $work 'cabal-store')
logs-dir: $(Join-Path $work 'cabal-logs')
"@ | Set-Content -LiteralPath $config -Encoding utf8NoBOM
    $dist = Join-Path $build 'dist'
    Push-Location -LiteralPath $build
    try {
        Invoke-Native $cabal @("--config-file=$config", 'build', 'exe:stillroom', '--offline', "--jobs=$Jobs",
            '--project-file=release.project', "--builddir=$dist", "--with-compiler=$ghc",
            '--disable-response-files', '--ar-options=--rsp-quoting=posix') | Out-Host
    } finally { Pop-Location }

    $plan = Get-Content -LiteralPath (Join-Path $dist 'cache/plan.json') -Raw | ConvertFrom-Json -AsHashtable
    $components = @($plan.'install-plan' | Where-Object { $_.'pkg-name' -eq 'stillroom' -and $_['component-name'] -eq 'exe:stillroom' })
    if ($components.Count -ne 1 -or -not $components[0]['bin-file']) { throw 'Could not locate the release executable in the Cabal plan.' }
    $exe = $components[0]
    $version = $exe.'pkg-version'
    if ($version -ne '2.0.0') { throw 'Update the version in Stillroom.rc and Stillroom.manifest when changing the Cabal version.' }

    $folder = "Stillroom-$version"
    $run = Join-Path $work "run-$([guid]::NewGuid().ToString('N'))"
    $stage = Join-Path $run "stage/$folder"
    $notices = Join-Path $stage 'licenses'
    $sources = Join-Path $stage 'sources'
    $null = New-Item -ItemType Directory -Path $stage, $notices, $sources, (Join-Path $stage 'prints'), (Join-Path $stage 'resources'), (Join-Path $stage 'music')
    $stagedExe = Join-Path $stage 'Stillroom.exe'
    Copy-Item -LiteralPath $exe.'bin-file' -Destination $stagedExe
    Invoke-Native $strip @('--strip-debug', $stagedExe)
    Copy-Item -LiteralPath (Join-Path $runtime $dllMember) -Destination $stage
    Copy-Item -LiteralPath (Join-Path $edition '../LICENSE') -Destination $stage
    $guide = Join-Path $edition 'Guide.txt'
    if (Test-Path -LiteralPath $guide -PathType Leaf) { Copy-Item -LiteralPath $guide -Destination $stage }
    foreach ($name in 'cape.png', 'reeds.png', 'sky.png', 'village.png') {
        Copy-Item -LiteralPath (Join-Path $edition "prints/$name") -Destination (Join-Path $stage 'prints')
    }
    foreach ($name in 'NotoSansJP.otf', 'OFL.txt', 'stillroom.ico') {
        Copy-Item -LiteralPath (Join-Path $edition "resources/$name") -Destination (Join-Path $stage 'resources')
    }
    foreach ($name in '01.wav', '02.wav', '03.wav', '04.wav', '05.wav', 'shore.wav') {
        Copy-Item -LiteralPath (Join-Path $edition "music/$name") -Destination (Join-Path $stage 'music')
    }

    Copy-Item -LiteralPath (Join-Path $gameIO 'LICENSE') -Destination (Join-Path $notices 'Haskell-Game-IO-LICENSE.txt')
    Copy-Item -LiteralPath (Join-Path $gameIO 'licenses/audio-codecs.txt') -Destination $notices
    Copy-Item -LiteralPath (Join-Path $licenseRoot 'runtime') -Destination $notices -Recurse
    Copy-Item -LiteralPath (Join-Path $licenseRoot 'gmp-package.json') -Destination $notices
    Copy-Item -LiteralPath $sourceArchive -Destination (Join-Path $sources ([Uri] $gmp.source.url).Segments[-1])
    Copy-Item -LiteralPath (Join-Path $PSScriptRoot 'THIRD-PARTY-NOTICES.txt') -Destination $stage
    $haskell = @(Copy-HaskellNotices $plan @($exe.id) $licenseRoot $notices | Sort-Object package)

    $peResources = (Invoke-Native $inspector @('--coff-resources', $stagedExe)) -join "`n"
    $embedded = [Text.Encoding]::Latin1.GetString([IO.File]::ReadAllBytes($stagedExe))
    if ($peResources -notmatch 'GROUP_ICON \(ID 14\)' -or $peResources -notmatch 'MANIFEST \(ID 24\)' -or
        -not $embedded.Contains('>PerMonitorV2</dpiAwareness>')) {
        throw 'Expected the icon and PerMonitorV2 manifest in Stillroom.exe.'
    }
    $versionInfo = (Get-Item -LiteralPath $stagedExe).VersionInfo
    if ($versionInfo.FileVersion -cne $version -or $versionInfo.ProductVersion -cne $version) {
        throw 'Windows version resources must match the Cabal package version.'
    }
    $systemDlls = @('advapi32.dll', 'avrt.dll', 'dbghelp.dll', 'dwmapi.dll', 'gdi32.dll', 'kernel32.dll',
        'msvcrt.dll', 'ntdll.dll', 'ole32.dll', 'rpcrt4.dll', 'shell32.dll', 'shlwapi.dll', 'user32.dll',
        'winmm.dll', 'ws2_32.dll', 'wsock32.dll')
    $audit = foreach ($file in 'Stillroom.exe', 'libgmp-10.dll') {
        $path = Join-Path $stage $file
        $imports = Get-PeImports $inspector $path
        foreach ($dll in $imports.Keys) {
            if ($dll -ne 'libgmp-10.dll' -and $dll -notin $systemDlls -and $dll -notlike 'api-ms-win-crt-*') {
                throw "Review unexpected PE import $dll in $file."
            }
        }
        $thunks = if ($file -eq 'Stillroom.exe') { Confirm-GmpThunks $nm $path $imports['libgmp-10.dll'] } else { 0 }
        [ordered] @{ file = $file; sha256 = Get-Sha256 $path; imports = @($imports.Keys | Sort-Object); gmpImportThunks = $thunks }
    }

    $gameIOVersion = @($plan.'install-plan' | Where-Object { $_.'pkg-name' -eq 'haskell-game-io' } |
        ForEach-Object { $_.'pkg-version' } | Sort-Object -Unique)
    [ordered] @{
        version = $version
        gameIO = $gameIOVersion -join ', '
        compiler = "ghc-$compiler"
        target = $target
        cabalVersion = $plan.'cabal-version'
        dpiAwareness = 'PerMonitorV2'
        gmp = $gmp
        binaries = $audit
        haskell = $haskell
    } | ConvertTo-Json -Depth 9 | Set-Content -LiteralPath (Join-Path $stage 'BUILD-INFO.json') -Encoding utf8NoBOM

    $zip = Join-Path $work "$folder-Windows-x64.zip"
    $pending = Join-Path $run 'package.zip'
    [IO.Compression.ZipFile]::CreateFromDirectory($stage, $pending, 'Optimal', $true)
    $receipt = if (-not $SkipRuntimeCheck) { Invoke-RuntimeCheck $pending $run $folder } else { $null }
    $digest = Get-Sha256 $pending
    [IO.File]::Move($pending, $zip, $true)
    "$digest  $(Split-Path -Leaf $zip)" | Set-Content -LiteralPath "$zip.sha256" -Encoding ascii
    [pscustomobject] @{ Zip = $zip; SHA256 = $digest; Bytes = (Get-Item -LiteralPath $zip).Length; RuntimeCheck = $receipt }
} finally {
    $lock.Dispose()
}
