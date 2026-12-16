# Runs update_data.py automatically every Monday at 9 a.m. (or as soon as the computer is next on).
#
#   powershell -ExecutionPolicy Bypass -File schedule_update.ps1            update the data files
#   powershell -ExecutionPolicy Bypass -File schedule_update.ps1 -Deploy    ...and redeploy the live app
#   powershell -ExecutionPolicy Bypass -File schedule_update.ps1 -Remove    stop running automatically
#
# Add -WhatIf to see what would happen without doing it. Results are logged in records\update.log.
[CmdletBinding(SupportsShouldProcess)]
param([switch]$Deploy, [switch]$Remove)

$ErrorActionPreference = "Stop"
$name = "Ethics Dashboard data update"

if ($Remove) {
    if ($PSCmdlet.ShouldProcess($name, "Remove scheduled task")) {
        Unregister-ScheduledTask -TaskName $name -Confirm:$false
        "Removed '$name'."
    }
    return
}

# pythonw.exe is Python without a console window
$python = & python -c "import sys; print(sys.executable)"
$pythonw = Join-Path (Split-Path $python) "pythonw.exe"
if (-not (Test-Path $pythonw)) { throw "pythonw.exe was not found next to $python" }

$arguments = '"{0}"' -f (Join-Path $PSScriptRoot "update_data.py")
if ($Deploy) { $arguments += " --deploy" }

$task = @{
    TaskName    = $name
    Description = "Scrapes the RUPD crime log and updates the dashboard's data files."
    Action      = New-ScheduledTaskAction -Execute $pythonw -Argument $arguments -WorkingDirectory $PSScriptRoot
    Trigger     = New-ScheduledTaskTrigger -Weekly -DaysOfWeek Monday -At 9am
    Settings    = New-ScheduledTaskSettingsSet -StartWhenAvailable -RunOnlyIfNetworkAvailable `
                    -AllowStartIfOnBatteries -DontStopIfGoingOnBatteries -ExecutionTimeLimit (New-TimeSpan -Hours 1)
}
if ($PSCmdlet.ShouldProcess("$pythonw $arguments", "Schedule every Monday at 9 a.m.")) {
    Register-ScheduledTask @task -Force | Out-Null
    "Scheduled '$name' for every Monday at 9 a.m."
}
