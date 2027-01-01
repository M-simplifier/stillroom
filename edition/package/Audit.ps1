# Audit functions adapted from Haskell Game IO tools/Package.ps1 (MIT).
<#
MIT License

Copyright (c) 2026 Masaya Shirasawa and contributors

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
#>

function Get-Sha256([string] $Path) {
    (Get-FileHash -LiteralPath $Path -Algorithm SHA256).Hash.ToLowerInvariant()
}

function Invoke-Native([string] $Command, [string[]] $Arguments) {
    & $Command @Arguments
    if ($LASTEXITCODE -ne 0) {
        throw "$(Split-Path -Leaf $Command) failed with exit code $LASTEXITCODE."
    }
}

function Get-PeImports([string] $Inspector, [string] $Path) {
    $report = @(Invoke-Native $Inspector @('--coff-imports', $Path))
    if ('Format: COFF-x86-64' -notin $report) { throw "Expected x64 PE in $Path." }
    $imports = [ordered] @{}
    $record = $null
    foreach ($line in $report) {
        if ($line -match '^\s+Name: (\S+\.dll)$') {
            $record = @{
                address = 0L
                symbols = [System.Collections.Generic.List[string]]::new()
            }
            $imports.Add($Matches[1].ToLowerInvariant(), $record)
        } elseif ($record -and $line -match '^\s+ImportAddressTableRVA: 0x([0-9a-f]+)$') {
            $record.address = [Convert]::ToInt64($Matches[1], 16)
        } elseif ($record -and $line -match '^\s+Symbol: (.*) \(\d+\)$') {
            $record.symbols.Add($Matches[1])
        }
    }
    if ($imports.Count -eq 0) { throw "Could not read PE imports for $Path." }
    $imports
}

function Confirm-GmpThunks([string] $Nm, [string] $Path, $GmpImport) {
    if (-not $GmpImport -or $GmpImport.address -eq 0 -or $GmpImport.symbols.Count -eq 0) {
        throw "$Path must import GMP through libgmp-10.dll."
    }

    $table = @{}
    for ($index = 0; $index -lt $GmpImport.symbols.Count; $index += 1) {
        $table.Add(($GmpImport.address + 8L * $index), $GmpImport.symbols[$index])
    }

    # Get the PE32+ image base and .text mapping to read the code at each COFF symbol.
    $bytes = [IO.File]::ReadAllBytes($Path)
    $pe = [BitConverter]::ToInt32($bytes, 0x3c)
    $optional = $pe + 24
    if ([BitConverter]::ToUInt32($bytes, $pe) -ne 0x4550 -or
        [BitConverter]::ToUInt16($bytes, $optional) -ne 0x20b) {
        throw "Invalid PE32+ header in $Path."
    }
    $base = [BitConverter]::ToInt64($bytes, $optional + 24)
    $section = $optional + [BitConverter]::ToUInt16($bytes, $pe + 20)
    $textRva = 0L
    for ($index = 0; $index -lt [BitConverter]::ToUInt16($bytes, $pe + 6); $index += 1) {
        $header = $section + 40 * $index
        if ([Text.Encoding]::ASCII.GetString($bytes, $header, 8).TrimEnd([char] 0) -eq '.text') {
            $textRva = [long] [BitConverter]::ToUInt32($bytes, $header + 12)
            $textSize = [long] [BitConverter]::ToUInt32($bytes, $header + 16)
            $textOffset = [long] [BitConverter]::ToUInt32($bytes, $header + 20)
            break
        }
    }
    if ($textRva -eq 0) { throw "Missing PE code section in $Path." }

    $symbols = Invoke-Native $Nm @('--defined-only', $Path)
    $thunks = 0
    foreach ($line in $symbols) {
        if ($line -cmatch '^([0-9a-fA-F]+)\s+([A-Za-z])\s+(__gmp\S+)$') {
            $rva = [Convert]::ToInt64($Matches[1], 16) - $base
            $kind = $Matches[2]
            $name = $Matches[3]
            if ($kind -ceq 'I') { continue }
            if ($kind -cne 'T' -or $rva -lt $textRva -or $rva + 6 -gt $textRva + $textSize) {
                throw "Embedded GMP symbol $name in $Path."
            }
            $offset = [int] ($textOffset + $rva - $textRva)
            $target = $rva + 6L + [BitConverter]::ToInt32($bytes, $offset + 2)
            # x64 ff 25 disp32 is an indirect JMP through a RIP-relative IAT slot.
            if ($bytes[$offset] -ne 0xff -or $bytes[$offset + 1] -ne 0x25 -or
                $table[$target] -cne $name) {
                throw "GMP symbol $name in $Path is not a thunk to its DLL import."
            }
            $thunks += 1
        }
    }
    if ($thunks -eq 0) { throw "No GMP thunk symbols remained for audit in $Path." }
    $thunks
}

function Copy-HaskellNotices($Plan, [string[]] $ReleaseUnitIds, [string] $NoticeRoot, [string] $Destination, $Studio) {
    $units = @{}
    foreach ($unit in $Plan.'install-plan') {
        $units.Add($unit.id, $unit)
    }
    $pending = [System.Collections.Generic.Stack[string]]::new()
    foreach ($id in $ReleaseUnitIds) { $pending.Push($id) }

    $manifest = Get-Content -Raw -LiteralPath (Join-Path $NoticeRoot 'haskell-manifest.json') |
        ConvertFrom-Json
    $notices = @{}
    foreach ($item in $manifest) {
        $notices.Add("$($item.package)-$($item.version)", @{ root = $NoticeRoot; item = $item })
    }
    # The Game IO manifest covers its own release. Ametsuchi bundles the notice for text.
    if (-not $notices.ContainsKey('text-2.1.3')) {
        $text = [ordered] @{
            package = 'text'
            version = '2.1.3'
            declaredLicense = 'BSD-2-Clause'
            source = 'https://downloads.haskell.org/ghc/9.14.1/ghc-9.14.1-src.tar.xz'
            sourceSha256 = $null
            notices = @(@{ path = 'text-2.1.3.txt'; sha256 = 'cf522e3d53b8d1768695fe5b66438baf4514fcd64b7a95739960f2f5b50c6ee8' })
        }
        $notices.Add('text-2.1.3', @{ root = (Join-Path $Studio['ametsuchi'].root 'licenses/windows'); item = $text })
    }

    $visited = [System.Collections.Generic.HashSet[string]]::new()
    $linkedStudio = [System.Collections.Generic.HashSet[string]]::new()
    while ($pending.Count -gt 0) {
        $id = $pending.Pop()
        if (-not $visited.Add($id)) { continue }
        $unit = $units[$id]
        if (-not $unit) { throw "Missing Cabal dependency $id." }
        foreach ($dependency in $unit['depends']) { $pending.Push($dependency) }
        $name = $unit.'pkg-name'
        $version = $unit.'pkg-version'
        if ($name -ceq 'stillroom') { continue }
        if ($Studio.Contains($name)) {
            $dependency = $Studio[$name]
            $origin = $unit['pkg-src']
            if ($unit.type -cne 'configured' -or $version -cne $dependency.version -or
                -not $origin -or $origin.type -cne 'local' -or [IO.Path]::GetFullPath($origin.path) -ne $dependency.root) {
                throw "Cabal did not use the reviewed checkout and version for $id."
            }
            if ($linkedStudio.Add($name)) {
                $copy = Join-Path $Destination $dependency.notice
                Copy-Item -LiteralPath (Join-Path $dependency.root 'LICENSE') -Destination $copy
                [ordered] @{
                    package = $name
                    version = $version
                    declaredLicense = 'MIT'
                    source = "https://github.com/M-simplifier/$name/tree/v$version"
                    sourceSha256 = $null
                    notices = @(@{ path = $dependency.notice; sha256 = Get-Sha256 $copy })
                }
            }
            continue
        }
        $noticeEntry = $notices["$name-$version"]
        if (-not $noticeEntry -or $unit.type -ne 'pre-existing') {
            throw "Review the bundled notices for $id before packaging this build."
        }
        foreach ($notice in $noticeEntry.item.notices) {
            $original = Join-Path $noticeEntry.root $notice.path
            if ((Get-Sha256 $original) -ne $notice.sha256) {
                throw "SHA-256 mismatch for notice $($notice.path)."
            }
            $copy = Join-Path $Destination $notice.path
            $null = New-Item -ItemType Directory -Force -Path (Split-Path -Parent $copy)
            Copy-Item -LiteralPath $original -Destination $copy
        }
        $noticeEntry.item
    }
    foreach ($name in $Studio.Keys) {
        if (-not $linkedStudio.Contains($name)) { throw "The release executable is missing its $name dependency." }
    }
}
