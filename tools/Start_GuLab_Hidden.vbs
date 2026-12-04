Set sh = CreateObject("WScript.Shell")
Set fso = CreateObject("Scripting.FileSystemObject")
root = fso.GetParentFolderName(fso.GetParentFolderName(WScript.ScriptFullName))
sh.CurrentDirectory = root
If Not fso.FolderExists(root & "\logs") Then fso.CreateFolder(root & "\logs")
q = Chr(34)
rs = "Rscript.exe"
custom = sh.ExpandEnvironmentStrings("%GULAB_RSCRIPT%")
If custom <> "%GULAB_RSCRIPT%" Then
  If fso.FileExists(custom) Then rs = custom
End If
If rs = "Rscript.exe" Then
  roots = Array("C:\Program Files\R", "C:\Program Files (x86)\R", sh.ExpandEnvironmentStrings("%LOCALAPPDATA%") & "\Programs\R")
  For Each r In roots
    If fso.FolderExists(r) Then
      For Each f In fso.GetFolder(r).SubFolders
        If fso.FileExists(f.Path & "\bin\Rscript.exe") Then rs = f.Path & "\bin\Rscript.exe"
      Next
    End If
  Next
End If
sh.Run "cmd /c " & q & q & rs & q & " run_server.R >> logs\server.log 2>&1" & q, 0, False
