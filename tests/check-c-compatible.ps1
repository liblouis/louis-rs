# Run the pinned C corpus with reviewed C-compatible expectations.
param(
    [Parameter(Mandatory)][string]$LiblouisRoot,
    [Parameter(Mandatory)][string]$Louis,
    [string]$M4 = 'm4',
    [Parameter(ValueFromRemainingArguments)][string[]]$CheckArguments
)
$ErrorActionPreference = 'Stop'
$root = (Resolve-Path -LiteralPath $LiblouisRoot).Path
$executable = (Resolve-Path -LiteralPath $Louis).Path
$replacements = @{
    'tests/braille-specs/arabic.grade2.issue.yaml' = 'arabic.grade2.issue.yaml'
    'tests/braille-specs/kn.yaml' = 'kn.yaml'
    'tests/yaml/mixed-case.yaml' = 'mixed-case.yaml'
}
# Hash UTF-8 text with LF endings, so Git's CRLF checkout setting is immaterial.
$sourceHashes = @{
    'tests/braille-specs/arabic.grade2.issue.yaml' = '2766fe79158226b408ca5563c113d8d21787dc1587b1e490ad648201bf247585'
    'tests/braille-specs/kn.yaml' = 'cf2f903eec5609d198b930693e03e93841c44106123c8db77edd94ebd5a43e14'
    'tests/yaml/mixed-case.yaml' = 'ba533d0c188e71bfb1c43bdcc86dfb38de61bd866513092b6a3c607a9030f404'
}
$files = Get-ChildItem (Join-Path $root 'tests/braille-specs'), (Join-Path $root 'tests/yaml') -Filter '*.yaml' -File | Sort-Object FullName
$seen = 0
$paths = foreach ($file in $files) {
    $relative = $file.FullName.Substring($root.Length + 1).Replace('\', '/')
    if ($replacements.ContainsKey($relative)) {
        $text = [IO.File]::ReadAllText($file.FullName).Replace("`r`n", "`n")
        $sha = [Security.Cryptography.SHA256]::Create()
        try {
            $digest = $sha.ComputeHash([Text.Encoding]::UTF8.GetBytes($text))
        } finally {
            $sha.Dispose()
        }
        $hash = [BitConverter]::ToString($digest).Replace('-', '').ToLowerInvariant()
        if ($hash -ne $sourceHashes[$relative]) {
            throw "Source fixture $relative differs from the reviewed liblouis revision."
        }
        $seen++
        (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot "c-compatible/$($replacements[$relative])")).Path
    } else {
        $file.FullName
    }
}
if ($seen -ne $replacements.Count) {
    throw "Expected all $($replacements.Count) source fixtures in the liblouis checkout; found $seen."
}
# tables/Makefile.am generates these with m4 -G; keep build products outside
# the pinned source checkout, and never depend on an installed NVDA's tables.
$m4Executable = (Get-Command $M4 -ErrorAction Stop).Source
$generated = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '../target/c-tables'))
New-Item -ItemType Directory -Force $generated | Out-Null
foreach ($name in @('nl-chardefs.uti', 'nl-NL-g0.utb')) {
    $start = [Diagnostics.ProcessStartInfo]::new()
    $start.FileName = $m4Executable
    $start.Arguments = "-G $name.in"
    $start.WorkingDirectory = Join-Path $root 'tables'
    $start.UseShellExecute = $false
    $start.CreateNoWindow = $true
    $start.RedirectStandardOutput = $true
    $start.StandardOutputEncoding = [Text.Encoding]::UTF8
    $process = [Diagnostics.Process]::Start($start)
    try {
        $text = $process.StandardOutput.ReadToEnd()
        $process.WaitForExit()
        if ($process.ExitCode -ne 0) { throw "m4 failed generating $name (exit $($process.ExitCode))." }
        [IO.File]::WriteAllText((Join-Path $generated $name), $text, [Text.UTF8Encoding]::new($false))
    } finally { $process.Dispose() }
}
$previous = $env:LOUIS_TABLE_PATH
try {
    $env:LOUIS_TABLE_PATH = @($generated, (Join-Path $root 'tables'), $root) -join [IO.Path]::PathSeparator
    & $executable check @paths @CheckArguments
    $result = $LASTEXITCODE
} finally {
    $env:LOUIS_TABLE_PATH = $previous
}
exit $result
