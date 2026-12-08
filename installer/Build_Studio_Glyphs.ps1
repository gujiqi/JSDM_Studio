param([Parameter(Mandatory = $true)][string]$LucideRoot)

$ErrorActionPreference = "Stop"
$www = Join-Path $PSScriptRoot "..\www"
$catalog = Get-Content -LiteralPath (Join-Path $www "studio-icons.js") -Raw
$roles = [regex]::Matches($catalog, '\["([a-z0-9-]+)", "[a-z]+", "[^"]+"\]')
$glyphs = @($roles | ForEach-Object { $_.Groups[1].Value } | Sort-Object -Unique)
if ($glyphs.Count -lt 20) { throw "Icon catalog did not contain its expected symbols." }

$sprite = New-Object System.Xml.XmlDocument
$ns = "http://www.w3.org/2000/svg"
$root = $sprite.CreateElement("svg", $ns)
[void]$sprite.AppendChild($root)
[void]$root.AppendChild($sprite.CreateComment(" Generated from lucide-static 0.468.0. See studio-glyphs.LICENSE.txt. "))
foreach ($glyph in $glyphs) {
  [xml]$source = Get-Content -LiteralPath (Join-Path $LucideRoot "icons\$glyph.svg") -Raw
  $symbol = $sprite.CreateElement("symbol", $ns)
  $symbol.SetAttribute("id", $glyph)
  $symbol.SetAttribute("viewBox", $source.DocumentElement.GetAttribute("viewBox"))
  foreach ($child in $source.DocumentElement.ChildNodes) {
    if ($child.NodeType -eq [System.Xml.XmlNodeType]::Element) {
      [void]$symbol.AppendChild($sprite.ImportNode($child, $true))
    }
  }
  [void]$root.AppendChild($symbol)
}
$sprite.Save((Join-Path $www "studio-glyphs.svg"))
Copy-Item -LiteralPath (Join-Path $LucideRoot "LICENSE") -Destination (Join-Path $www "studio-glyphs.LICENSE.txt") -Force
Write-Host "Generated $($glyphs.Count) local symbols."
