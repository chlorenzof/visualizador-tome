# Visualizador Tomé · Zafarrancho y Caleta Quichiuto

Aplicación Shiny (R) para gestionar la cartera de campamentos de la comuna de Tomé y los proyectos **Zafarrancho** y **Caleta Quichiuto**:
cartera con decisión de gestión por campamento (trabajar / evaluar / debe salir / derivar a otra unidad), datos del terreno y propietarios editables,
mapa (polígonos CNC + sitios), embudo de Zafarrancho (Sankey, cupos vs cabida), ficha de Quichiuto, personas/familias con edición,
reuniones, asistencia, actas e historial de cambios. La base de datos es un Excel (`Base_Datos_Tome.xlsx`) con respaldo automático antes de cada guardado.

> **Este repositorio no contiene datos de familias.** La base real (nombres, RUN, teléfonos) se mantiene fuera de Git (`.gitignore`).
> Al primer arranque la app crea una base vacía desde `plantilla/Base_Datos_Tome.xlsx` (solo los 13 campamentos del CNC de Tomé).

## Usar en tu computador (Windows)
1. Instala R y copia esta carpeta.
2. Doble clic en `Abrir_Visualizador.vbs` (instala los paquetes la primera vez y abre el navegador).
3. Copia tu `Base_Datos_Tome.xlsx` a la carpeta (si no hay una, se crea vacía).

También: `shiny::runApp(".")` desde RStudio. Paquetes: ver `instalar_paquetes.R`.

## Publicar en línea
La app **escribe en un Excel en disco**, así que necesita un servidor con **disco persistente**.
`shinyapps.io` no sirve para esto (su disco se borra al reiniciar y perderías las ediciones).

Opciones que funcionan: un servidor propio/VPS, Render o Fly.io con volumen persistente, o Posit Connect con almacenamiento persistente.

```bash
docker build -t visualizador-tome .
docker run -p 3838:3838 -v tome_datos:/data \
  -e TOME_PASSWORD='una-clave-larga' -e TOME_USER='serviu' visualizador-tome
```

| Variable | Para qué |
|---|---|
| `TOME_DATA_DIR` | Carpeta de datos (Excel, `respaldos_visualizador/`, `adjuntos_visualizador/`). En Docker: `/data`. |
| `TOME_PASSWORD` | Clave de acceso. La app **no entrega ningún dato** hasta validarla. Con Docker es obligatoria. |
| `TOME_USER` | Usuario opcional que se pide junto con la clave. |

Para cargar tu base real en el servidor, copia tu `Base_Datos_Tome.xlsx` al volumen `/data` (con la app detenida).
Usa siempre HTTPS (lo da el proveedor o un proxy como Caddy/Nginx): la clave viaja por la red.
La clave única es una protección básica; si lo van a usar varias personas con datos de RUN, conviene un acceso por cuenta (SSO/Posit Connect).
La imagen Docker no fue construida ni probada todavía.

## Estructura
```
app.R            interfaz y servidor
R/               datos.R (lectura/escritura y reglas), graficos.R, mapas.R, asistencia.R, utils.R
mapas/           polígonos CNC de Tomé (GeoJSON) y sitios (KMZ/KML)
plantilla/       base vacía para el primer arranque
www/leaflet/     librería del mapa (sin depender de internet para el código)
tests/smoke.R    prueba de humo (base temporal)
```

## Reglas de datos que conviene conocer
- `Nodo_Final` y `Cupo_Final` se calculan con la lógica de la planilla de Zafarrancho y se escriben de vuelta en el Excel.
- Las estrategias del proyecto se comparan con el CNC en la cartera; un campamento puede tener **estrategia propia** y marcarse «no usar CNC» (ej. desalojados).
- Parámetros editables en la hoja `Parametros`: cabida de Zafarrancho (`Zafarrancho_Meta_Cupos`), % desde campamentos, cabida de Quichiuto (`Quichiuto_Cabida`), estrategias.
- La Greda (Penco) no es campamento de la comuna: sus familias pueden estar en Zafarrancho, pero no aparece en la cartera ni en el mapa.

## Pruebas
```bash
Rscript tests/smoke.R
```

## Versión web para el celular (GitHub Pages)

Carpeta `web/`: visor móvil (Campamentos + mapa, Proyectos con gráfico migratorio de Zafarrancho y Quichiuto, Familias).
Solo trae datos públicos (polígonos y campos del CNC). Los datos de familias se cargan desde tu `Base_Datos_Tome.xlsx`
en el propio dispositivo y **no se suben a ningún servidor**. Es de consulta; la edición sigue en la app R.
Enlace: https://chlorenzof.github.io/visualizador-tome/

### Perfiles (equipo SERVIU y dirigenta de comité)
- **Equipo SERVIU**: acceso completo (edición, Excel cifrado, aceptar/rechazar solicitudes).
- **Dirigenta (Los Pinos / Zafarrancho)**: ve campamentos, solo el proyecto Zafarrancho, y nombre + RUN + estado de las familias inscritas; puede **solicitar ingreso de familias** y ve la respuesta (con observación si se rechaza).
- Los datos de la dirigenta van en `datos/dirigenta.enc` (cifrado aparte; ella no puede abrir el archivo del equipo). Se publica desde Datos → «Actualizar acceso de la dirigenta».
- Las solicitudes viajan por **Supabase** (gratis) con reglas RLS: `supabase/setup.sql`.

**Configurar Supabase**
1. supabase.com → New project. 2. Authentication → Users → *Add user* ×2 (admin y dirigenta, «Auto Confirm»). La **clave de la dirigenta = su clave de datos** (≥10 caracteres).
3. SQL Editor → pegar `supabase/setup.sql` (cambiando los 2 correos) → Run.
4. Project Settings → API → copiar **Project URL** y **anon public key** a `web/config.js`. Nunca publicar la `service_role`.

Logo SERVIU: bloque en el encabezado, logo completo en la pantalla de ingreso y banner al pie.
