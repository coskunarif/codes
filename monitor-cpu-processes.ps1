# Monitor high CPU usage processes
# Gets processes using more than 50% CPU based on total CPU time

# Get all processes with CPU information
$processes = Get-Process | Where-Object { $_.CPU -ne $null }

# Sort by CPU time (descending) and display top consumers
$highCpuProcesses = $processes | Sort-Object CPU -Descending | Select-Object -First 20

foreach ($process in $highCpuProcesses)
{
    # Calculate CPU seconds
    $cpuSeconds = [math]::Round($process.CPU, 2)

    # Display process info
    Write-Host ("Process: " + $process.Name + " (ID: " + $process.Id + ")")
    Write-Host ("  Total CPU Time: " + $cpuSeconds + " seconds")
    Write-Host ("  Memory (MB): " + [math]::Round($process.WorkingSet64 / 1MB, 2))
    Write-Host ""
}
