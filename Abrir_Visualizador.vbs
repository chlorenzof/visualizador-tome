Option Explicit
' Abre el Visualizador Tome sin ventana negra. Para cerrarlo: boton "Cerrar visualizador" dentro de la pagina.
Dim sh, fso, dir, rs, cmd, log, port, url, t0, ok, http
Set sh  = CreateObject("WScript.Shell")
Set fso = CreateObject("Scripting.FileSystemObject")
dir  = fso.GetParentFolderName(WScript.ScriptFullName)
log  = dir & "\visualizador_log.txt"
port = 3841
url  = "http://127.0.0.1:" & port

If Responde(url) Then
  sh.Run url, 1, False
  WScript.Quit
End If

rs = BuscarRscript()
If rs = "" Then
  MsgBox "No encontre R (Rscript.exe) en este equipo." & vbCrLf & vbCrLf & "Abre la app desde RStudio (app.R > Run App) o instala R desde https://cran.r-project.org", vbExclamation, "Visualizador Tome"
  WScript.Quit
End If

sh.CurrentDirectory = dir
If Not fso.FileExists(dir & "\instalar_paquetes.R") Then MsgBox "Falta instalar_paquetes.R en la carpeta de la app.", vbExclamation : WScript.Quit
If Not fso.FileExists(dir & "\visualizador_log.txt") Then MsgBox "Primera vez con esta version de R: se instalaran los paquetes necesarios (puede tardar varios minutos). Se abrira el navegador solo cuando termine. Presiona Aceptar y espera.", vbInformation, "Visualizador Tome"
cmd = "cmd /c """ & Chr(34) & rs & Chr(34) & " -e " & Chr(34) & "source('instalar_paquetes.R'); shiny::runApp('.', port=" & port & ", host='127.0.0.1', launch.browser=FALSE)" & Chr(34) & " > " & Chr(34) & log & Chr(34) & " 2>&1" & Chr(34)
sh.Run cmd, 0, False

' Esperar hasta 15 min (la primera vez instala paquetes) a que la app responda
ok = False
t0 = Timer
Do While Timer - t0 < 900
  WScript.Sleep 1000
  If Responde(url) Then ok = True : Exit Do
Loop

If ok Then
  sh.Run url, 1, False
Else
  MsgBox "La app no logro iniciar. Detalle del error (ultimas lineas de visualizador_log.txt):" & vbCrLf & vbCrLf & UltimasLineas(log, 12), vbExclamation, "Visualizador Tome"
End If

Function Responde(u)
  On Error Resume Next
  Dim h : Set h = CreateObject("MSXML2.ServerXMLHTTP.6.0")
  h.setTimeouts 1000, 1000, 1000, 1000
  h.open "GET", u, False
  h.send
  Responde = (Err.Number = 0 And h.status = 200)
  On Error GoTo 0
End Function

Function UltimasLineas(f, n)
  Dim ts, txt, a, i, r
  If Not fso.FileExists(f) Then UltimasLineas = "(no hay archivo de registro)" : Exit Function
  Set ts = fso.OpenTextFile(f, 1) 
  If ts.AtEndOfStream Then UltimasLineas = "(registro vacio)" : ts.Close : Exit Function
  txt = ts.ReadAll : ts.Close
  a = Split(txt, vbLf)
  r = ""
  For i = IIf0(UBound(a) - n) To UBound(a)
    r = r & a(i) & vbCrLf
  Next
  UltimasLineas = r
End Function

Function IIf0(x)
  If x < 0 Then IIf0 = 0 Else IIf0 = x
End Function

Function BuscarRscript()
  Dim bases, b, sub1, best, bestName, cand, e, o
  best = "" : bestName = ""
  bases = Array(sh.ExpandEnvironmentStrings("%ProgramFiles%") & "\R", _
                sh.ExpandEnvironmentStrings("%ProgramW6432%") & "\R", _
                sh.ExpandEnvironmentStrings("%ProgramFiles(x86)%") & "\R", _
                sh.ExpandEnvironmentStrings("%LOCALAPPDATA%") & "\Programs\R")
  For Each b In bases
    If fso.FolderExists(b) Then
      For Each sub1 In fso.GetFolder(b).SubFolders
        cand = sub1.Path & "\bin\Rscript.exe"
        If fso.FileExists(cand) Then
          If sub1.Name > bestName Then best = cand : bestName = sub1.Name
        End If
      Next
    End If
  Next
  If best = "" Then
    On Error Resume Next
    Set e = sh.Exec("cmd /c where Rscript")
    o = Trim(Split(e.StdOut.ReadAll, vbCrLf)(0))
    If o <> "" Then best = o
    On Error GoTo 0
  End If
  BuscarRscript = best
End Function
