# Used by run.bat: prints the path of the newest Rscript.exe on this computer that can run
# (nothing if none).
#
# Same rule as kitverse's windows/install.ps1: every R in the registry, on PATH and in the usual
# folders, the highest version wins. The registry "current version" alone is not enough: with
# several R versions installed it can still point at an old one (4.5.3 while 4.6.2 is there), and
# the Start menu opens the new one, so packages end up in two libraries. kitJoin and kitsUI share
# this file; change both.
#
# Computer labs put R in many places: Program Files, Program Files (x86), C:\R or D:\R, only in
# the registry or on PATH, or (installed without admin rights) %LOCALAPPDATA%\Programs\R. Some
# labs block programs in some folders (AppLocker / software restriction policies); an R that
# cannot run is skipped, and its error is written to stderr (run.bat only reads stdout).
#
# KITVERSE_RSCRIPT, when set to an Rscript.exe that runs, wins over everything else.
#
# -Roots replaces the folders searched; -NoRegistry also skips PATH; -NoRunCheck does not try to
# run each Rscript (the tests use empty files).
#
# This file is ASCII on purpose: Windows PowerShell 5.1 reads a .ps1 without a BOM in the local
# code page.
param(
  [string[]]$Roots = @("$env:ProgramFiles\R", "${env:ProgramFiles(x86)}\R",
                       "$env:LOCALAPPDATA\Programs\R", "$env:USERPROFILE\Documents\R",
                       'C:\R', 'D:\R'),
  [switch]$NoRegistry,
  [switch]$NoRunCheck
)

function Test-RscriptRuns($rscript) {
  if ($NoRunCheck) { return $null }
  try {
    $out = & $rscript -e "cat('KIT_OK')" 2>&1 | Out-String
    if ($out -match 'KIT_OK') { return $null }
    if (-not $out) { $out = "exit code $LASTEXITCODE" }
    return $out.Trim()
  } catch {
    return $_.Exception.Message
  }
}

if ($env:KITVERSE_RSCRIPT -and (Test-Path $env:KITVERSE_RSCRIPT)) {
  if (-not (Test-RscriptRuns $env:KITVERSE_RSCRIPT)) {
    Write-Output $env:KITVERSE_RSCRIPT
    exit 0
  }
}

$dirs = @()
if (-not $NoRegistry) {
  # The "current version" and every version subkey, 64- and 32-bit views
  foreach ($hive in 'HKCU:', 'HKLM:') {
    foreach ($sub in 'SOFTWARE\R-core\R64', 'SOFTWARE\R-core\R', 'SOFTWARE\WOW6432Node\R-core\R') {
      $key = "$hive\$sub"
      if (-not (Test-Path $key)) { continue }
      $p = (Get-ItemProperty $key -ErrorAction SilentlyContinue).InstallPath
      if ($p) { $dirs += $p }
      Get-ChildItem $key -ErrorAction SilentlyContinue | ForEach-Object {
        $q = (Get-ItemProperty $_.PSPath -ErrorAction SilentlyContinue).InstallPath
        if ($q) { $dirs += $q }
      }
    }
  }
  # Rscript on PATH (a place the lab chose): up to the R home folder
  $onPath = Get-Command Rscript.exe -ErrorAction SilentlyContinue
  if ($onPath -and $onPath.Source) {
    $d = Split-Path (Split-Path $onPath.Source -Parent) -Parent
    if ((Split-Path $d -Leaf) -eq 'bin') { $d = Split-Path $d -Parent }
    $dirs += $d
  }
}
foreach ($root in $Roots) {
  if ($root -and (Test-Path $root)) {
    # only folders like R-4.5.3 (the same folder can hold others, such as bin)
    $dirs += Get-ChildItem $root -Directory -ErrorAction SilentlyContinue |
      Where-Object { $_.Name -match '^R-\d+\.\d+(\.\d+)?$' } |
      ForEach-Object { $_.FullName }
  }
}

# The version comes from the folder name (R-4.6.2); a folder whose name has none (a custom place)
# goes last. 64-bit R has bin\x64\Rscript.exe next to bin\Rscript.exe.
$found = foreach ($d in ($dirs | Where-Object { $_ } | Select-Object -Unique)) {
  foreach ($rel in 'bin\x64\Rscript.exe', 'bin\Rscript.exe') {
    $exe = Join-Path $d $rel
    if (Test-Path $exe) {
      $leaf = Split-Path $d -Leaf
      $v = if ($leaf -match '^R-(\d+\.\d+(\.\d+)?)$') { [version]$Matches[1] } else { [version]'0.0' }
      [pscustomobject]@{ Path = $exe; Version = $v }
      break
    }
  }
}

foreach ($cand in ($found | Sort-Object Version -Descending)) {
  $err = Test-RscriptRuns $cand.Path
  if (-not $err) {
    Write-Output $cand.Path
    exit 0
  }
  [Console]::Error.WriteLine("Skipped $($cand.Path): $err")
}
