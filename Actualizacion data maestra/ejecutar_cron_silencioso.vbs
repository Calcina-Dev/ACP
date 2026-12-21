Set objShell = CreateObject("WScript.Shell")
objShell.Run "powershell.exe -NoProfile -ExecutionPolicy Bypass -WindowStyle Hidden -File ""D:\ACP\Actualizacion data maestra\ejecutar_cron_data_maestra.ps1""", 0, False
