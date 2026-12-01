param([int]$Puerto = 3001)

$base = "http://127.0.0.1:$Puerto"
$script:total = 0
$script:fallos = 0

function Verificar($nombre, $condicion) {
    $script:total++
    if ($condicion) {
        Write-Host "  [OK]    $nombre"
    } else {
        Write-Host "  [FALLA] $nombre"
        $script:fallos++
    }
}

function Cerca($a, $b) {
    return ([math]::Abs([double]$a - [double]$b) -lt 0.001)
}

function Json($objeto) {
    return ($objeto | ConvertTo-Json -Compress)
}

function Fecha($dias) {
    return (Get-Date).AddDays($dias).ToString("yyyy-MM-dd", [Globalization.CultureInfo]::InvariantCulture)
}

function Cantidad($lista) {
    if ($null -eq $lista) { return 0 }
    return @($lista).Count
}

function Titulos($bloques) {
    return ((@($bloques) | ForEach-Object { $_.titulo }) -join ",")
}

function Total($bloques) {
    $suma = 0.0
    foreach ($b in @($bloques)) { $suma += [double]$b.horas }
    return $suma
}

function Llamar($metodo, $ruta, $cuerpo) {
    $datos = @{ Method = $metodo; Uri = "$base$ruta" }
    if ($null -ne $cuerpo) {
        $datos.ContentType = "application/json"
        $datos.Body = $cuerpo
    }
    return Invoke-RestMethod @datos
}

# Devuelve el codigo HTTP del error, o 0 si la peticion no fallo.
function CodigoError($metodo, $ruta, $cuerpo) {
    try {
        [void](Llamar $metodo $ruta $cuerpo)
        return 0
    } catch {
        if ($_.Exception.Response) { return [int]$_.Exception.Response.StatusCode }
        return -1
    }
}

function Rechaza($nombre, $codigo, $metodo, $ruta, $cuerpo) {
    Verificar "$nombre (codigo $codigo)" ((CodigoError $metodo $ruta $cuerpo) -eq $codigo)
}

# ---------------------------------------------------------------
# Condiciones previas
# ---------------------------------------------------------------

Write-Host "Pruebas de punta a punta contra $base"
Write-Host ""

try {
    $estado = Llamar "GET" "/api/estado" $null
} catch {
    Write-Host "No se pudo conectar con el servidor en $base."
    Write-Host "Arrancalo primero con: cabal run planificador -- prueba.db $Puerto"
    exit 1
}

if ((Cantidad $estado.materias) -ne 0 -or (Cantidad $estado.actividades) -ne 0) {
    Write-Host "La base del servidor ya tiene datos. Detenlo, borra prueba.db y arrancalo otra vez."
    exit 1
}

# ---------------------------------------------------------------
# Interfaz
# ---------------------------------------------------------------

Write-Host "Archivos de la interfaz"
foreach ($ruta in @("/", "/estilos.css", "/api.js", "/app.js")) {
    $respuesta = Invoke-WebRequest -UseBasicParsing -Uri "$base$ruta"
    Verificar "GET $ruta responde 200" ($respuesta.StatusCode -eq 200)
}
$portada = Invoke-WebRequest -UseBasicParsing -Uri "$base/"
Verificar "la pagina principal tiene el titulo del proyecto" ($portada.Content -match "Planificador Inteligente")

Write-Host ""
Write-Host "Estado inicial"
Verificar "base nueva: 0 horas disponibles" (Cerca $estado.horasDisponibles 0)

# ---------------------------------------------------------------
# Registro de datos
# ---------------------------------------------------------------

Write-Host ""
Write-Host "Registro de datos"
$m1 = Llamar "POST" "/api/materias" (Json @{ nombre = "Calculo"; dificultad = "Alto" })
$m2 = Llamar "POST" "/api/materias" (Json @{ nombre = "Historia"; dificultad = "Bajo" })
$m3 = Llamar "POST" "/api/materias" (Json @{ nombre = "Programacion"; dificultad = "Medio" })
Verificar "las materias reciben ids 1, 2 y 3" (($m1.id -eq 1) -and ($m2.id -eq 2) -and ($m3.id -eq 3))

$a1 = Llamar "POST" "/api/actividades" (Json @{ titulo = "Examen parcial";   materiaId = $m1.id; fechaEntrega = (Fecha 2);  horasEstimadas = 4 })
$a2 = Llamar "POST" "/api/actividades" (Json @{ titulo = "Ensayo";           materiaId = $m2.id; fechaEntrega = (Fecha 30); horasEstimadas = 3 })
$a3 = Llamar "POST" "/api/actividades" (Json @{ titulo = "Proyecto Haskell"; materiaId = $m3.id; fechaEntrega = (Fecha 3);  horasEstimadas = 5 })
$a4 = Llamar "POST" "/api/actividades" (Json @{ titulo = "Lectura";          materiaId = $m2.id; fechaEntrega = (Fecha 5);  horasEstimadas = 2 })
[void](Llamar "PUT" "/api/actividades/$($a4.id)/completar" $null)
[void](Llamar "PUT" "/api/horas" (Json @{ horas = 6 }))

$estado = Llamar "GET" "/api/estado" $null
$completadas = @($estado.actividades | Where-Object { $_.completada })
Verificar "el estado tiene 3 materias" ((Cantidad $estado.materias) -eq 3)
Verificar "el estado tiene 4 actividades" ((Cantidad $estado.actividades) -eq 4)
Verificar "solo Lectura figura como completada" (($completadas.Count -eq 1) -and ($completadas[0].titulo -eq "Lectura"))
Verificar "las horas disponibles son 6" (Cerca $estado.horasDisponibles 6)
Verificar "Calculo conserva su dificultad Alto" (@($estado.materias)[0].dificultad -eq "Alto")

# ---------------------------------------------------------------
# Generacion y reorganizacion del horario
# ---------------------------------------------------------------

Write-Host ""
Write-Host "Horario con 6 horas disponibles"
$h = Llamar "POST" "/api/horario" $null
$b = @($h.bloques)
Verificar "el horario tiene 2 bloques" ($b.Count -eq 2)
Verificar "solo aparecen las dos urgentes, en orden de prioridad" ((Titulos $b) -eq "Examen parcial,Proyecto Haskell")
Verificar "las horas repartidas son 2.93 y 3.06" (($b.Count -eq 2) -and (Cerca $b[0].horas 2.93) -and (Cerca $b[1].horas 3.06))
Verificar "el total no supera las horas disponibles" ((Total $b) -le 6.001)

Write-Host ""
Write-Host "Horario con 20 horas disponibles"
[void](Llamar "PUT" "/api/horas" (Json @{ horas = 20 }))
$h = Llamar "POST" "/api/horario" $null
$b = @($h.bloques)
Verificar "entran las 3 pendientes, urgentes primero" ((Titulos $b) -eq "Examen parcial,Proyecto Haskell,Ensayo")
Verificar "cada una recibe lo que necesita: 6, 6.25 y 3 horas" (($b.Count -eq 3) -and (Cerca $b[0].horas 6) -and (Cerca $b[1].horas 6.25) -and (Cerca $b[2].horas 3))
Verificar "la actividad completada nunca aparece" ((Titulos $b) -notmatch "Lectura")

Write-Host ""
Write-Host "Reorganizacion al completar el examen"
[void](Llamar "PUT" "/api/actividades/$($a1.id)/completar" $null)
[void](Llamar "PUT" "/api/horas" (Json @{ horas = 6 }))
$h = Llamar "POST" "/api/horario" $null
$b = @($h.bloques)
Verificar "el horario se reorganiza y queda solo el proyecto" ((Titulos $b) -eq "Proyecto Haskell")
Verificar "el proyecto recibe las 6 horas disponibles" (($b.Count -eq 1) -and (Cerca $b[0].horas 6))

Write-Host ""
Write-Host "Casos limite del horario"
[void](Llamar "PUT" "/api/horas" (Json @{ horas = 0 }))
$h = Llamar "POST" "/api/horario" $null
Verificar "con 0 horas el horario esta vacio" ((Cantidad $h.bloques) -eq 0)

[void](Llamar "PUT" "/api/actividades/$($a2.id)/completar" $null)
[void](Llamar "PUT" "/api/actividades/$($a3.id)/completar" $null)
[void](Llamar "PUT" "/api/horas" (Json @{ horas = 20 }))
$h = Llamar "POST" "/api/horario" $null
Verificar "con todo completado el horario esta vacio" ((Cantidad $h.bloques) -eq 0)

# ---------------------------------------------------------------
# Datos invalidos
# ---------------------------------------------------------------

Write-Host ""
Write-Host "Datos invalidos (deben ser rechazados)"
$largo = "a" * 61

Rechaza "materia sin nombre"              400 "POST" "/api/materias" (Json @{ nombre = "";       dificultad = "Alto" })
Rechaza "materia con nombre de espacios"  400 "POST" "/api/materias" (Json @{ nombre = "   ";    dificultad = "Alto" })
Rechaza "materia con nombre de 61 letras" 400 "POST" "/api/materias" (Json @{ nombre = $largo;  dificultad = "Alto" })
Rechaza "materia con dificultad invalida" 400 "POST" "/api/materias" (Json @{ nombre = "Fisica"; dificultad = "Extremo" })
Rechaza "actividad con materia inexistente" 400 "POST" "/api/actividades" (Json @{ titulo = "X"; materiaId = 999;     fechaEntrega = (Fecha 5); horasEstimadas = 2 })
Rechaza "actividad sin titulo"              400 "POST" "/api/actividades" (Json @{ titulo = "";  materiaId = $m1.id; fechaEntrega = (Fecha 5); horasEstimadas = 2 })
Rechaza "actividad con 0 horas"             400 "POST" "/api/actividades" (Json @{ titulo = "X"; materiaId = $m1.id; fechaEntrega = (Fecha 5); horasEstimadas = 0 })
Rechaza "actividad con 501 horas"           400 "POST" "/api/actividades" (Json @{ titulo = "X"; materiaId = $m1.id; fechaEntrega = (Fecha 5); horasEstimadas = 501 })
Rechaza "actividad con fecha imposible"     400 "POST" "/api/actividades" (Json @{ titulo = "X"; materiaId = $m1.id; fechaEntrega = "2026-13-45"; horasEstimadas = 2 })
Rechaza "horas disponibles negativas"       400 "PUT" "/api/horas" (Json @{ horas = -1 })
Rechaza "horas disponibles mayores a 1000"  400 "PUT" "/api/horas" (Json @{ horas = 1001 })
Rechaza "JSON incompleto"                   400 "POST" "/api/materias" '{"nombre":'
Rechaza "completar una actividad inexistente" 404 "PUT" "/api/actividades/999/completar" $null
Rechaza "ruta inexistente"                    404 "GET" "/api/nada" $null

$estado = Llamar "GET" "/api/estado" $null
Verificar "lo rechazado no se guardo: siguen 3 materias" ((Cantidad $estado.materias) -eq 3)
Verificar "lo rechazado no se guardo: siguen 4 actividades" ((Cantidad $estado.actividades) -eq 4)

# ---------------------------------------------------------------
# Tratamiento de textos
# ---------------------------------------------------------------

Write-Host ""
Write-Host "Tratamiento de textos"
[void](Llamar "POST" "/api/materias" (Json @{ nombre = "  Fisica  "; dificultad = "Medio" }))
[void](Llamar "POST" "/api/materias" (Json @{ nombre = "<b>negrita</b>"; dificultad = "Bajo" }))
$estado = Llamar "GET" "/api/estado" $null
$ms = @($estado.materias)
Verificar "los espacios sobrantes del nombre se recortan" (($ms.Count -eq 5) -and ($ms[3].nombre -eq "Fisica"))
Verificar "un nombre con etiquetas HTML se guarda tal cual" (($ms.Count -eq 5) -and ($ms[4].nombre -eq "<b>negrita</b>"))

# ---------------------------------------------------------------
# Resumen
# ---------------------------------------------------------------

Write-Host ""
Write-Host "$($script:total - $script:fallos) de $($script:total) pruebas correctas"
if ($script:fallos -gt 0) { exit 1 }