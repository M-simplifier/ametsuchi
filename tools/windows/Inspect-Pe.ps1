# SPDX-License-Identifier: MIT

function Get-PeReport([string] $ReadObj, [string] $Binary) {
    $report = (& $ReadObj --file-headers --sections --coff-imports $Binary) -join [char] 10
    if ($report -notmatch '(?m)^Format: COFF-x86-64$') {
        throw "Expected an x64 PE image in $Binary."
    }
    if ($report -match '(?m)^DelayImport \{') {
        throw "Review the delay-loaded imports in $Binary."
    }

    $imports = @{}
    foreach ($block in [regex]::Matches($report, '(?ms)^Import \{\n(.*?)^\}')) {
        $record = $block.Groups[1].Value
        $name = [regex]::Match($record, '(?m)^  Name: (\S+\.dll)$').Groups[1].Value
        $iat = [regex]::Match($record, '(?m)^  ImportAddressTableRVA: 0x([0-9A-Fa-f]+)$')
        if (-not $name -or -not $iat.Success) {
            throw "Could not read an import descriptor in $Binary."
        }
        $imports.Add($name.ToLowerInvariant(), @{
            IatRva = [Convert]::ToInt64($iat.Groups[1].Value, 16)
            Symbols = @([regex]::Matches($record, '(?m)^  Symbol: (\S*) \(\d+\)$') |
                ForEach-Object { $_.Groups[1].Value })
        })
    }
    if (!$imports.Count) {
        throw "Could not read any PE imports in $Binary."
    }

    $systemDlls = @(
        'advapi32.dll', 'dbghelp.dll', 'gdi32.dll', 'kernel32.dll', 'msvcrt.dll',
        'ntdll.dll', 'ole32.dll', 'rpcrt4.dll', 'shell32.dll', 'shlwapi.dll',
        'user32.dll', 'winmm.dll', 'ws2_32.dll', 'wsock32.dll'
    )
    foreach ($name in $imports.Keys) {
        if ($name -eq 'libgmp-10.dll' -and [IO.Path]::GetExtension($Binary) -eq '.exe') {
            continue
        }
        if ($name -notin $systemDlls -and $name -notmatch '^api-ms-win-crt-[a-z]+-l\d+-\d+-\d+\.dll$') {
            throw "Unexpected runtime dependency $name in $Binary."
        }
    }

    @{
        Imports = $imports
        Headers = $report
    }
}

function Test-GmpImportThunks([string] $Nm, [string] $Exe, $Pe) {
    $gmp = $Pe.Imports['libgmp-10.dll']
    if (!$gmp -or !$gmp.IatRva -or !$gmp.Symbols.Count) {
        throw "$Exe must load GNU MP from libgmp-10.dll."
    }

    $image = [regex]::Match($Pe.Headers, '(?m)^  ImageBase: 0x([0-9A-Fa-f]+)$')
    $code = [regex]::Match($Pe.Headers,
        '(?ms)^    Name: \.text \([^\n]+\)\n[^}]*?VirtualAddress: 0x([0-9A-Fa-f]+)\n +RawDataSize: (\d+)\n +PointerToRawData: 0x([0-9A-Fa-f]+)')
    if (!$image.Success -or !$code.Success) {
        throw "Could not locate the PE image base and code section in $Exe."
    }
    $imageBase = [Convert]::ToInt64($image.Groups[1].Value, 16)
    $codeStart = $imageBase + [Convert]::ToInt64($code.Groups[1].Value, 16)
    $codeSize = [long] $code.Groups[2].Value
    $codeOffset = [Convert]::ToInt64($code.Groups[3].Value, 16)

    # Each x64 import consumes one eight-byte slot in the PE import address table.
    $slots = [Collections.Generic.Dictionary[string, long]]::new([StringComparer]::Ordinal)
    for ($i = 0; $i -lt $gmp.Symbols.Count; $i++) {
        $name = $gmp.Symbols[$i]
        if (!$name) {
            throw 'The GNU MP import library must import by name.'
        }
        $slots.Add($name, $imageBase + $gmp.IatRva + 8L * $i)
    }

    $bytes = [IO.File]::ReadAllBytes($Exe)
    $thunks = 0
    foreach ($line in (& $Nm --defined-only --format=posix $Exe)) {
        if ($line -cnotmatch '^(?:__imp_)?__gmp') { continue }
        $symbol = $line -split '\s+'
        $name = $symbol[0]
        $kind = $symbol[1]
        $address = [Convert]::ToInt64($symbol[2], 16)
        if ($name.StartsWith('__imp_', [StringComparison]::Ordinal)) {
            $imported = $name.Substring(6)
            if (!$slots.ContainsKey($imported) -or $slots[$imported] -ne $address) {
                throw "GNU MP import symbol $name does not point into its DLL's table."
            }
            continue
        }

        $offset = $codeOffset + $address - $codeStart
        if ($kind -cne 'T' -or $address -lt $codeStart -or
            $address + 6 -gt $codeStart + $codeSize -or $offset + 6 -gt $bytes.Length) {
            throw "Embedded GNU MP symbol $name in $Exe."
        }
        # An x64 FF 25 disp32 instruction jumps through one RIP-relative import slot.
        $jumpTarget = $address + 6 + [BitConverter]::ToInt32($bytes, $offset + 2)
        if ($bytes[$offset] -ne 0xff -or $bytes[$offset + 1] -ne 0x25 -or
            !$slots.ContainsKey($name) -or $slots[$name] -ne $jumpTarget) {
            throw "GNU MP symbol $name is not a jump to its DLL import."
        }
        $thunks++
    }
    if (!$thunks) {
        throw "No GNU MP function thunks were found in $Exe."
    }
    $thunks
}
