# Used by run.bat: prints the path of the newest Rscript.exe on this computer (nothing if none).
#
# Same rule as kitverse's windows/install.ps1: every R in the registry and in the usual folders,
# the highest version wins. The registry alone is not enough: with several R versions installed it
# can still point at an old one (4.5.3 while 4.6.2 is there), and the Start menu opens the new one,
# so packages end up in two libraries. kitJoin and kitsUI share this file; change both.
#
# This file is ASCII on purpose: Windows PowerShell 5.1 reads a .ps1 without a BOM in the local
# code page.
param(
  [string[]]$Roots = @("$env:ProgramFiles\R", "$env:LOCALAPPDATA\Programs\R"),
  [switch]$NoRegistry
)

$dirs = @()
if (-not $NoRegistry) {
  foreach ($key in 'HKCU:\SOFTWARE\R-core\R64', 'HKLM:\SOFTWARE\R-core\R64',
                   'HKCU:\SOFTWARE\R-core\R', 'HKLM:\SOFTWARE\R-core\R') {
    if (Test-Path $key) {
      $p = (Get-ItemProperty $key -ErrorAction SilentlyContinue).InstallPath
      if ($p) { $dirs += $p }
    }
  }
}
foreach ($root in $Roots) {
  if ($root -and (Test-Path $root)) {
    # only folders like R-4.5.3 (the same folder can hold others, such as bin)
    $dirs += Get-ChildItem $root -Directory |
      Where-Object { $_.Name -match '^R-\d+\.\d+(\.\d+)?$' } |
      ForEach-Object { $_.FullName }
  }
}

# The version comes from the folder name (R-4.6.2); a folder whose name has none (a custom place)
# goes last. 64-bit R has bin\x64\Rscript.exe next to bin\Rscript.exe.
$found = foreach ($d in ($dirs | Select-Object -Unique)) {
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
$best = $found | Sort-Object Version -Descending | Select-Object -First 1
if ($best) { Write-Output $best.Path }
