param(
  [string]$PptxPath = "D:\Projects\shicha\presentation\时差分析.pptx",
  [string]$OutDir = "C:\Users\lry1\.gemini\antigravity\brain\4e7b39dd-60da-4ed4-8cfe-b79dc0efd166\scratch\v3_png"
)
$ErrorActionPreference = 'Stop'
New-Item -ItemType Directory -Force -Path $OutDir | Out-Null

$app = New-Object -ComObject PowerPoint.Application
$pres = $null
try {
  $pres = $app.Presentations.Open($PptxPath, $true, $false, $false)
  $charts = 0; $links = 0; $anims = 0; $trans = 0
  for ($i = 1; $i -le $pres.Slides.Count; $i++) {
    $sl = $pres.Slides.Item($i)
    $anims += $sl.TimeLine.MainSequence.Count
    if ($sl.SlideShowTransition.EntryEffect -ne 0) { $trans++ }
    foreach ($sh in $sl.Shapes) {
      if ($sh.HasChart -eq -1) { $charts++ }
      try { if ($sh.ActionSettings.Item(1).Hyperlink.Address) { $links++ } } catch {}
    }
    $sl.Export((Join-Path $OutDir ("slide_{0:D2}.png" -f $i)), "PNG", 1600, 900)
  }
  Write-Host "VERIFY OK | Slides=$($pres.Slides.Count) | Charts=$charts | Hyperlinks=$links | Animations=$anims | Transitions=$trans"
} finally {
  if ($pres -ne $null) { $pres.Close() }
  $app.Quit()
  [System.Runtime.InteropServices.Marshal]::ReleaseComObject($app) | Out-Null
}
