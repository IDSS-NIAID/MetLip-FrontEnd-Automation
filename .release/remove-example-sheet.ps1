$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName System.IO.Compression.FileSystem
$target = Join-Path (Get-Location) 'inst/stitching/example_data/shared_metadata.xlsx'
$temporary = Join-Path (Get-Location) '.release/shared_metadata_data_only.xlsx'
$source = [System.IO.Compression.ZipFile]::OpenRead($target)
$outputStream = [System.IO.File]::Open($temporary, [System.IO.FileMode]::Create)
$output = New-Object System.IO.Compression.ZipArchive($outputStream, [System.IO.Compression.ZipArchiveMode]::Create, $false)
$edited = @('xl/workbook.xml', 'xl/_rels/workbook.xml.rels', '[Content_Types].xml', 'docProps/app.xml')
$removed = @('xl/worksheets/sheet2.xml', 'xl/calcChain.xml')
try {
  foreach ($entry in $source.Entries) {
    if ($entry.FullName -in $removed) { continue }
    $destination = $output.CreateEntry($entry.FullName, [System.IO.Compression.CompressionLevel]::Optimal)
    $destination.LastWriteTime = $entry.LastWriteTime
    $inputPart = $entry.Open()
    $outputPart = $destination.Open()
    try {
      if ($entry.FullName -notin $edited) { $inputPart.CopyTo($outputPart); continue }
      $reader = New-Object System.IO.StreamReader($inputPart)
      $document = New-Object System.Xml.XmlDocument
      $document.PreserveWhitespace = $true
      $document.LoadXml($reader.ReadToEnd())
      switch ($entry.FullName) {
        'xl/workbook.xml' {
          $sheets = @($document.SelectNodes('//*[local-name()="sheets"]/*[local-name()="sheet"]'))
          if (($sheets | Where-Object { $_.GetAttribute('name') -eq 'Data' }).Count -ne 1) { throw 'Expected Data sheet missing.' }
          foreach ($sheet in $sheets) {
            if ($sheet.GetAttribute('name') -eq 'Sheet1') { [void]$sheet.ParentNode.RemoveChild($sheet) }
          }
          foreach ($view in $document.SelectNodes('//*[local-name()="workbookView"]')) { $view.SetAttribute('activeTab', '0') }
          $calc = $document.SelectSingleNode('//*[local-name()="calcPr"]')
          $calc.SetAttribute('calcMode', 'autoNoTable')
          $calc.SetAttribute('iterate', '1')
          $calc.SetAttribute('iterateCount', '100')
          $calc.SetAttribute('iterateDelta', '0.001')
        }
        'xl/_rels/workbook.xml.rels' {
          foreach ($relationship in @($document.DocumentElement.ChildNodes)) {
            if ($relationship.GetAttribute('Target') -in @('worksheets/sheet2.xml', 'calcChain.xml')) {
              [void]$relationship.ParentNode.RemoveChild($relationship)
            }
          }
        }
        '[Content_Types].xml' {
          foreach ($part in @($document.DocumentElement.ChildNodes)) {
            if ($part.GetAttribute('PartName') -in @('/xl/worksheets/sheet2.xml', '/xl/calcChain.xml')) {
              [void]$part.ParentNode.RemoveChild($part)
            }
          }
        }
        'docProps/app.xml' {
          $titles = $document.SelectSingleNode('//*[local-name()="TitlesOfParts"]/*[local-name()="vector"]')
          foreach ($title in @($titles.ChildNodes)) { if ($title.InnerText -eq 'Sheet1') { [void]$titles.RemoveChild($title) } }
          $titles.SetAttribute('size', '1')
          $document.SelectSingleNode('//*[local-name()="HeadingPairs"]//*[local-name()="i4"]').InnerText = '1'
        }
      }
      $settings = New-Object System.Xml.XmlWriterSettings
      $settings.Encoding = New-Object System.Text.UTF8Encoding($false)
      $settings.CloseOutput = $false
      $writer = [System.Xml.XmlWriter]::Create($outputPart, $settings)
      try { $document.Save($writer) } finally { $writer.Dispose() }
    } finally { $inputPart.Dispose(); $outputPart.Dispose() }
  }
} finally { $output.Dispose(); $source.Dispose() }
# The Data worksheet and all its shared strings, styles and other resources
# were copied as unchanged byte streams; only workbook-level tab records changed.
Copy-Item -LiteralPath $temporary -Destination $target -Force
Write-Output 'Bundled metadata now contains Data only.'
