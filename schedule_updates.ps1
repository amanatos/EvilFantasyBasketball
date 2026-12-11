# Runs update_site.cmd every hour while you are signed in to this computer, with no window popping up.
# To stop it:  Unregister-ScheduledTask "Evil Fantasy Basketball scores"
$cmd = Join-Path $PSScriptRoot "update_site.cmd"
$action = New-ScheduledTaskAction -Execute "conhost.exe" -Argument "--headless cmd.exe /c `"`"$cmd`"`""
$trigger = New-ScheduledTaskTrigger -Once -At (Get-Date).AddMinutes(1) -RepetitionInterval (New-TimeSpan -Hours 1)
$settings = New-ScheduledTaskSettingsSet -StartWhenAvailable -AllowStartIfOnBatteries -DontStopIfGoingOnBatteries -ExecutionTimeLimit (New-TimeSpan -Hours 2)
Register-ScheduledTask -TaskName "Evil Fantasy Basketball scores" -Action $action -Trigger $trigger -Settings $settings -Force
