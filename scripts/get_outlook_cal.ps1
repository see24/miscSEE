param([string]$outFile)

$outlook = New-Object -ComObject Outlook.Application
$namespace = $outlook.GetNamespace("MAPI")
$calendar = $namespace.GetDefaultFolder(9)

$items = $calendar.Items
$items.Sort("[Start]")
$items.IncludeRecurrences = $true

$startDate = (Get-Date).AddDays(-7)
$endDate = (Get-Date).AddYears(1)

$startStr = $startDate.ToString("MM/dd/yyyy hh:mm tt")
$endStr   = $endDate.ToString("MM/dd/yyyy hh:mm tt")

$filter = "[Start] >= '$startStr' AND [Start] <= '$endStr'"

Write-Host "Filter: $filter"

$items = $items.Restrict($filter)

$results = foreach ($item in $items) {
    try {
        [PSCustomObject]@{
            Subject = $item.Subject
            Start = $item.Start
            End = $item.End
            Location = $item.Location
            Categories = $item.Categories
            BusyStatus = $item.BusyStatus
            AllDayEvent = $item.AllDayEvent
            Organizer = $item.Organizer
            Duration = $item.Duration
            CreationTime = $item.CreationTime
            LastModificationTime = $item.LastModificationTime
        }
    } catch {}
}

$results | Export-Csv -Path $outFile -NoTypeInformation -Encoding UTF8
