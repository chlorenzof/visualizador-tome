# ==============================================================================
#  VISUALIZADOR BBDD  -  COMUNA DE TOMÉ   (proyectos Zafarrancho y Caleta Quichiuto)
#  (R + Shiny)   -   ejecutar con:  shiny::runApp(".")   (o doble clic en Abrir_Visualizador.vbs)
#
#  Variables de entorno (modo en línea / servidor):
#    TOME_DATA_DIR   carpeta donde viven los DATOS (Excel, respaldos, adjuntos). Por defecto: la carpeta de la app.
#    TOME_PASSWORD   si se define, la app pide clave antes de mostrar cualquier dato (y oculta "Cerrar visualizador").
#    TOME_USER       (opcional) usuario que se pide junto con la clave.
#    TOME_HOSTED=1   modo servidor sin clave (no recomendado con datos reales).
# ==============================================================================
suppressPackageStartupMessages({
  library(shiny); library(bslib); library(DT); library(dplyr); library(plotly)
})

# Carpeta de la app (donde está este app.R) y carga explícita de los archivos de R/
APP_DIR <- normalizePath(getwd(), winslash = "/")
if (!dir.exists(file.path(APP_DIR, "R")) && file.exists(file.path(APP_DIR, "VisualizadorTome", "R", "utils.R")))
  APP_DIR <- file.path(APP_DIR, "VisualizadorTome")
if (!dir.exists(file.path(APP_DIR, "R")))
  stop("No encuentro la carpeta 'R' junto a app.R (", APP_DIR, "). Copia la carpeta completa del visualizador, ",
       "incluyendo las subcarpetas 'R', 'mapas' y 'www'.")
for (f in c("utils.R", "datos.R", "mapas.R", "asistencia.R", "graficos.R"))
  source(file.path(APP_DIR, "R", f), encoding = "UTF-8", local = FALSE)

PASSWORD <- Sys.getenv("TOME_PASSWORD", unset = "")
LOGIN_USER <- Sys.getenv("TOME_USER", unset = "")
if (identical(Sys.getenv("TOME_REQUIRE_PASSWORD"), "1") && !nzchar(PASSWORD))
  stop("Falta definir TOME_PASSWORD: la app no arranca en modo en línea sin clave de acceso.")
HOSTED   <- nzchar(PASSWORD) || identical(Sys.getenv("TOME_HOSTED"), "1")
DATA_DIR <- Sys.getenv("TOME_DATA_DIR", unset = APP_DIR)
if (!dir.exists(DATA_DIR)) dir.create(DATA_DIR, recursive = TRUE, showWarnings = FALSE)
DATA_DIR <- normalizePath(DATA_DIR, winslash = "/")

DB_FILE  <- find_db(DATA_DIR)
if (is.na(DB_FILE)) {                    # primer arranque: se crea la base vacía desde la plantilla
  plantilla <- file.path(APP_DIR, "plantilla", "Base_Datos_Tome.xlsx")
  if (file.exists(plantilla) && file.copy(plantilla, file.path(DATA_DIR, "Base_Datos_Tome.xlsx"))) {
    message("[Visualizador] No había base: se creó Base_Datos_Tome.xlsx vacía en ", DATA_DIR)
    DB_FILE <- find_db(DATA_DIR)
  }
}
MAPAS_SITIOS <- NULL; CNC <- NULL

if (!is.na(DB_FILE)) {
  asegurar_hojas_app(DB_FILE)            # crea Reuniones/Asistencia/Registros/Historial_App si faltan
  dir_adj <- file.path(dirname(DB_FILE), "adjuntos_visualizador")
  if (!dir.exists(dir_adj)) dir.create(dir_adj, recursive = TRUE)
  addResourcePath("adjuntos", dir_adj)
  MAPAS_SITIOS <- tryCatch(cargar_mapas(file.path(APP_DIR, "mapas")), error = function(e) { message("[mapas] ", conditionMessage(e)); NULL })
  CNC <- tryCatch(cargar_cnc(file.path(APP_DIR, "mapas")), error = function(e) { message("[CNC] ", conditionMessage(e)); NULL })
}

DT_ES <- list(search = "Buscar:", lengthMenu = "Mostrar _MENU_", info = "Mostrando _START_ a _END_ de _TOTAL_",
              infoEmpty = "Sin registros", infoFiltered = "(filtrado de _MAX_)", zeroRecords = "Sin resultados",
              emptyTable = "Sin datos", paginate = list(previous = "Anterior", `next` = "Siguiente", first = "Primero", last = "Último"))

tabla_dt <- function(df, sel = "none", paginas = 25, ...) {
  DT::datatable(df, rownames = FALSE, selection = sel, class = "compact stripe hover", escape = TRUE,
                options = list(pageLength = paginas, scrollX = TRUE, language = DT_ES,
                               lengthMenu = c(10, 25, 50, 100, 500), dom = "lfrtip"), ...)
}

kpi <- function(titulo, valor, sub = NULL, color = "#1F4E79") {
  div(class = "kpi", style = paste0("border-left:6px solid ", color),
      div(class = "kpi-t", titulo), div(class = "kpi-v", valor), if (!is.null(sub)) div(class = "kpi-s", sub))
}

barra_progreso <- function(valor, meta, etiqueta) {
  if (is.na(meta) || meta <= 0) return(p(class = "nota", "Meta no definida."))
  pct <- round(100 * valor / meta)
  tagList(div(class = "nota", etiqueta),
          div(class = "progreso", div(style = paste0("width:", min(pct, 100), "%")), span(paste0(valor, " de ", meta, " (", pct, "%)"))))
}

chip_gestion <- function(g) span(class = "chip", style = paste0("background:", PAL_GESTION[[g]]), g)

CSS <- "
.kpi{background:#fff;border-radius:8px;padding:10px 14px;box-shadow:0 1px 4px rgba(0,0,0,.12);height:100%}
.kpi-t{font-size:.78rem;color:#555;text-transform:uppercase;letter-spacing:.4px}
.kpi-v{font-size:1.9rem;font-weight:700;line-height:1.15}
.kpi-s{font-size:.8rem;color:#666}
.progreso{height:26px;background:#e9ecef;border-radius:13px;overflow:hidden;position:relative;margin-bottom:8px}
.progreso>div{height:100%;background:#1b9e77}
.progreso>span{position:absolute;left:12px;top:2px;font-weight:600;color:#000}
.obs-item{border-left:4px solid #adb5bd;padding:4px 10px;margin:4px 0;background:#f8f9fa;font-size:.92rem}
.obs-f{font-size:.75rem;color:#666;text-transform:uppercase}
.chip{display:inline-block;padding:1px 8px;border-radius:10px;font-size:.78rem;color:#fff;margin:2px 4px 2px 0}
.nota{font-size:.82rem;color:#666}
pre.prompt{white-space:pre-wrap;background:#f1f3f5;padding:10px;border-radius:6px;font-size:.82rem;max-height:340px;overflow:auto}
.dataTables_wrapper{font-size:.9rem}
.navbar{background-color:#1F4E79 !important}
.navbar .nav-link,.navbar .navbar-brand{color:#fff !important}
.navbar .nav-link.active{font-weight:700;border-bottom:3px solid #ffd166}
.dataTables_length,.dataTables_filter{display:inline-block;margin-right:18px}
.dataTables_length label,.dataTables_filter label{display:inline-flex;align-items:center;gap:6px;margin-bottom:6px}
.grupo-card{border-radius:8px;padding:10px 12px;color:#222;background:#fff;box-shadow:0 1px 4px rgba(0,0,0,.12);height:100%}
.grupo-card h6{margin:0 0 6px 0;font-weight:700}
#tome_map{height:660px;border-radius:8px;border:1px solid #ccc}
.leaflet-container .lbl{background:transparent;border:none;box-shadow:none;color:#fff;font-weight:800;text-shadow:0 0 3px #000,0 0 3px #000}
.leyenda-mapa{background:rgba(255,255,255,.93);padding:8px 10px;border-radius:8px;font-size:12px;line-height:1.5;box-shadow:0 1px 6px rgba(0,0,0,.3)}
.leyenda-mapa i{display:inline-block;width:12px;height:12px;margin-right:6px;border:1px solid #666;vertical-align:-1px}
.alerta-ficha{background:#fff3cd;border-left:5px solid #e6ab02;padding:8px 12px;border-radius:4px;font-size:.9rem}
"

JS_MAPA <- "
(function(){
  var map=null, capaC=null, capaS=null, capaL=null, base={}, baseAct=null, leyenda=null;
  function init(){
    if(map) return true;
    var el=document.getElementById('tome_map'); if(!el || typeof L==='undefined') return false;
    if(el.offsetHeight<50) el.style.height='660px';
    map=L.map(el,{zoomControl:true}).setView([-36.595,-72.945],12);
    base.sat=L.tileLayer('https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}',{maxZoom:19,attribution:'Imagen: Esri'});
    base.osm=L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png',{maxZoom:19,attribution:'© OpenStreetMap'});
    base.sat.addTo(map); baseAct='sat';
    capaC=L.layerGroup().addTo(map); capaS=L.layerGroup().addTo(map); capaL=L.layerGroup().addTo(map);
    return true;
  }
  function poly(o,opts){
    var p=L.polygon(o.coords,Object.assign({color:'#ffffff',weight:1.5,fillColor:o.color,fillOpacity:0.7},opts||{}));
    if(o.popup) p.bindPopup(o.popup,{maxWidth:320});
    if(o.tip) p.bindTooltip(o.tip,{sticky:true});
    return p;
  }
  var pend=null, cargando=false;
  function cargarLeaflet(cb){
    var el=document.getElementById('tome_map');
    if(cargando) return; cargando=true;
    if(el) el.innerHTML='<div style=\"padding:20px;color:#555\">Cargando el mapa…</div>';
    var l=document.createElement('link'); l.rel='stylesheet'; l.href='https://unpkg.com/leaflet@1.9.4/dist/leaflet.css'; document.head.appendChild(l);
    var sc=document.createElement('script'); sc.src='https://unpkg.com/leaflet@1.9.4/dist/leaflet.js';
    sc.onload=function(){ if(el) el.innerHTML=''; cb(); };
    sc.onerror=function(){ if(el) el.innerHTML='<div style=\"padding:20px;color:#b00\">No se pudo cargar la librería del mapa (leaflet). Revisa la conexión a internet y recarga la página (F5).</div>'; };
    document.head.appendChild(sc);
  }
  function registrar(){ Shiny.addCustomMessageHandler('tome_map', function(m){ pend=m; aplicar(m); }); }
  if(window.Shiny && Shiny.addCustomMessageHandler) registrar(); else $(document).on('shiny:connected', registrar);
  function aplicar(m){
    if(!init()){ cargarLeaflet(function(){ aplicar(pend); }); return; }
    if(m.base && m.base!==baseAct){ map.removeLayer(base[baseAct]); base[m.base].addTo(map); baseAct=m.base; }
    capaC.clearLayers(); capaS.clearLayers(); capaL.clearLayers();
    var b=[];
    (m.camps||[]).forEach(function(o){ var p=poly(o,{weight:2.5,color:o.borde||'#ffffff',fillOpacity:0.55}); capaC.addLayer(p); b.push(p.getBounds());
      if(o.etiqueta){ L.marker(o.centro,{icon:L.divIcon({className:'lbl',html:o.etiqueta,iconSize:[160,16],iconAnchor:[80,8]}),interactive:false}).addTo(capaL); } });
    (m.sitios||[]).forEach(function(o){ var p=poly(o,{weight:1.2}); capaS.addLayer(p); b.push(p.getBounds());
      if(o.etq && o.centro){ L.marker(o.centro,{icon:L.divIcon({className:'lbl',html:o.etq,iconSize:[30,14],iconAnchor:[15,7]}),interactive:false}).addTo(capaL); } });
    if(leyenda){ map.removeControl(leyenda); leyenda=null; }
    if(m.leyenda && m.leyenda.length){
      leyenda=L.control({position:'bottomright'});
      leyenda.onAdd=function(){ var d=L.DomUtil.create('div','leyenda-mapa'); d.innerHTML=m.leyenda.map(function(x){return '<div><i style=\"background:'+x.color+'\"></i>'+x.label+'</div>';}).join(''); return d; };
      leyenda.addTo(map);
    }
    setTimeout(function(){ map.invalidateSize(); if(b.length){ var g=b[0]; b.forEach(function(x){g=g.extend(x);}); map.fitBounds(g,{padding:[30,30],maxZoom:m.maxZoom||19}); } },250);
  }
  $(document).on('shown.bs.tab', function(){ if(map) setTimeout(function(){map.invalidateSize();},200); else if(pend) aplicar(pend); });
})();
"

# ==============================================================================
#  INTERFAZ
# ==============================================================================
ui <- page_navbar(
  id = "nav", title = "Comuna de Tomé · Zafarrancho y Caleta Quichiuto", fillable = FALSE,
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#1F4E79"),
  header = tags$head(tags$style(HTML(CSS)),
    tags$link(rel = "stylesheet", href = "leaflet/leaflet.css"),
    tags$script(src = "leaflet/leaflet.js"),
    tags$script(HTML("Shiny.addCustomMessageHandler('copiar', function(t){navigator.clipboard.writeText(t);});
      Shiny.addCustomMessageHandler('hij_cerrado', function(m){document.body.innerHTML='<div style=\"font-family:sans-serif;text-align:center;margin-top:20vh\"><h2>Visualizador cerrado</h2><p>Ya puedes cerrar esta pestaña.</p></div>';});")),
    tags$script(HTML(JS_MAPA)),
    if (nzchar(PASSWORD)) tagList(
      tags$style(HTML("#login_overlay{position:fixed;inset:0;z-index:99999;background:#1F4E79;display:flex;align-items:center;justify-content:center}
        #login_box{background:#fff;border-radius:10px;padding:28px 32px;width:340px;box-shadow:0 8px 30px rgba(0,0,0,.35)}")),
      tags$div(id = "login_overlay", tags$div(id = "login_box",
        h4("Visualizador Tomé"), p(class = "text-muted", "Acceso restringido"),
        if (nzchar(LOGIN_USER)) textInput("login_user", "Usuario"),
        passwordInput("login_pw", "Clave"),
        actionButton("login_go", "Entrar", class = "btn-primary w-100"),
        tags$div(id = "login_msg", class = "text-danger mt-2", style = "min-height:1.4em"))),
      tags$script(HTML("$(document).on('keydown','#login_pw,#login_user',function(e){if(e.key==='Enter'){$('#login_pw').trigger('change');setTimeout(function(){$('#login_go').click();},150);}});
        Shiny.addCustomMessageHandler('login_ok',function(m){$('#login_overlay').remove();});
        Shiny.addCustomMessageHandler('login_err',function(m){$('#login_msg').text(m);});")))),

  # ---------------------------------------------------------------- RESUMEN
  nav_panel("Resumen",
    uiOutput("res_cartera_kpis"),
    br(),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Los campamentos de Tomé según la gestión que podemos hacer"),
           plotlyOutput("res_cartera", height = 330)),
      card(card_header("Avance de cupos de Zafarrancho"), uiOutput("res_cupos"),
           hr(), uiOutput("res_quichiuto"))),
    layout_columns(col_widths = c(7, 5),
      card(card_header("Destino de las familias por campamento"),
           radioButtons("res_modo", NULL, c("Cantidad" = "n", "Porcentaje" = "p"), inline = TRUE),
           plotlyOutput("res_barras", height = 380)),
      card(card_header("Asistencia a reuniones"), plotlyOutput("res_asist", height = 340))),
    card(card_header("Resumen por campamento"), DTOutput("res_tabla"))
  ),

  # ---------------------------------------------------------------- CARTERA
  nav_panel("Cartera de campamentos",
    p(class = "nota", "Aquí defines qué hacemos con cada campamento de Tomé: ",
      strong("Trabajando"), " (los que podemos sacar adelante), ", strong("Debe salir"),
      " (la estrategia del Servicio no va por el mismo camino que las familias) o ",
      strong("Derivar a otra unidad"), " (ya no podemos hacer más nosotros). Cada cambio queda en el historial."),
    uiOutput("cart_grupos"),
    br(),
    layout_sidebar(
      sidebar = sidebar(width = 300, title = "Filtros",
        textInput("c_txt", "Buscar (nombre, folio, responsable…)"),
        selectizeInput("c_gestion", "Gestión", GESTIONES, multiple = TRUE, options = list(placeholder = "Todas")),
        selectizeInput("c_proyecto", "Proyecto vinculado", c("Zafarrancho", "Quichiuto", "(ninguno)"), multiple = TRUE, options = list(placeholder = "Todos")),
        selectizeInput("c_estrategia", "Estrategia (vigente)", choices = NULL, multiple = TRUE, options = list(placeholder = "Todas")),
        selectizeInput("c_alin", "Alineación con el CNC", choices = NULL, multiple = TRUE, options = list(placeholder = "Todas")),
        selectizeInput("c_comuna", "Comuna", choices = NULL, multiple = TRUE, options = list(placeholder = "Todas")),
        p(class = "nota", "«Alineación»: compara la estrategia del proyecto (hoja Parametros) con la que figura en el CNC. ",
          "Si dice «Distinta ⚠», el Servicio y el proyecto van por caminos diferentes.")),
      card(card_header(uiOutput("c_titulo")), DTOutput("c_tabla"),
           div(class = "mt-2",
               actionButton("c_nuevo", "➕ Agregar campamento", class = "btn-sm btn-outline-success"),
               downloadButton("c_dl", "Descargar (Excel)", class = "btn-sm btn-outline-primary ms-2"))),
      uiOutput("c_panel")
    )
  ),

  # ---------------------------------------------------------------- MAPA
  nav_panel("Mapa",
    layout_sidebar(
      sidebar = sidebar(width = 300, title = "Mapa de Tomé",
        selectInput("m_camp", "Ir a un campamento", choices = "Toda la comuna"),
        checkboxGroupInput("m_capas", "Capas", c("Campamentos (CNC)" = "camps", "Sitios (KMZ)" = "sitios"), selected = c("camps", "sitios")),
        radioButtons("m_col_camp", "Colorear campamentos por", c("Gestión", "Proyecto", "Estrategia", "Alineación"), selected = "Gestión"),
        radioButtons("m_col_sitio", "Colorear sitios por", c("Condición", "Destino", "Ocupación", "Asistencia"), selected = "Condición"),
        checkboxInput("m_etq", "Mostrar nombres y n° de sitio", TRUE),
        radioButtons("m_base", "Fondo", c("Satélite" = "sat", "Calles" = "osm"), inline = TRUE),
        uiOutput("m_info"),
        p(class = "nota", "Los polígonos de campamentos vienen del shape nacional (CNC) filtrado para Tomé. ",
          "Los sitios vienen de los KMZ de la carpeta 'mapas' y se unen con la base por campamento + n° de sitio. ",
          "Haz clic en un polígono para ver el detalle. Necesita internet para el fondo del mapa.")),
      card(card_header("Campamentos y sitios"), div(id = "tome_map")),
      card(card_header("Sitios con familia que no aparecen en el mapa / sitios del mapa sin familia"), DTOutput("m_sin_mapa"))
    )
  ),

  # ---------------------------------------------------------------- ZAFARRANCHO
  nav_panel("Zafarrancho",
    uiOutput("z_kpis"),
    br(),
    layout_sidebar(
      sidebar = sidebar(width = 280, title = "Filtros",
        selectizeInput("z_camp", "Campamentos", choices = NULL, multiple = TRUE, options = list(placeholder = "Todos")),
        checkboxInput("z_reg", "Incluir familias regulares", TRUE),
        p(class = "nota", "El gráfico sigue el embudo de tu planilla: campamento → etapa (catastro, vive, hábil, subsidio, aplicado) → resultado. ",
          "Los cupos son las familias cuyo nodo final dice «Va al proyecto» o «Ingresa al proyecto».")),
      card(card_header("Migración del campamento al proyecto Zafarrancho"), plotlyOutput("z_sankey", height = 620)),
      card(card_header("Resumen por campamento (como la Tabla_Resumen)"), DTOutput("z_tabla"),
           div(class = "mt-2",
               downloadButton("z_dl", "Descargar tabla resumen (Excel)", class = "btn-sm btn-outline-primary"),
               downloadButton("z_dl_compat", "Excel compatible con tus scripts R (Familias/Campamentos/Parametros)", class = "btn-sm btn-outline-secondary ms-2"))),
      card(card_header("Detalle del embudo (cuántas familias hay en cada nodo)"), DTOutput("z_nodos"))
    )
  ),

  # ---------------------------------------------------------------- QUICHIUTO
  nav_panel("Caleta Quichiuto",
    uiOutput("q_kpis"),
    br(),
    layout_columns(col_widths = c(7, 5),
      card(card_header("Sitios y hogares (levantamiento de 38 sitios)"),
           layout_columns(col_widths = c(4, 4, 4),
             selectizeInput("q_tipo", "Tipo de sitio", choices = NULL, multiple = TRUE, options = list(placeholder = "Todos")),
             selectizeInput("q_hab", "Factibilización", c("Hábil", "No hábil", "Sin determinar"), multiple = TRUE, options = list(placeholder = "Todas")),
             selectizeInput("q_ocup", "Ocupación", names(PAL_OCUP)[1:5], multiple = TRUE, options = list(placeholder = "Todas"))),
           DTOutput("qs_tabla"),
           downloadButton("q_dl", "Descargar (Excel)", class = "btn-sm btn-outline-primary mt-2")),
      div(
        card(card_header("Factibilización por ocupación"), plotlyOutput("q_graf", height = 280)),
        card(card_header("¿Coinciden las cifras de las distintas fuentes?"), DTOutput("q_cuadra"),
             p(class = "nota", "Para Quichiuto hay números distintos según la fuente. Conviene decidir cuál es la oficial."))
      )),
    card(card_header("Ficha de diagnóstico territorial (SERVIU)"),
         uiOutput("q_ficha_aviso"),
         selectizeInput("q_ficha_sec", "Sección", choices = NULL, multiple = TRUE, options = list(placeholder = "Todas")),
         DTOutput("q_ficha"))
  ),

  # ---------------------------------------------------------------- PERSONAS
  nav_panel("Personas",
    layout_sidebar(
      sidebar = sidebar(width = 340, title = "Buscadores y filtros", open = "desktop",
        textInput("p_txt", "Buscar (nombre, RUN, teléfono, sitio, ID, observaciones…)", placeholder = "ej: 12345678, Rojas, renuncio"),
        selectInput("p_preset", "Búsquedas rápidas",
          c("(ninguna)" = "", "Zafarrancho: van al cupo y nunca han asistido" = "va_sin_asist",
            "Zafarrancho: hábiles sin definir si van" = "hab_sin_def",
            "Zafarrancho: embudo incompleto (revisar)" = "revisar",
            "Zafarrancho: hábiles que NO van" = "hab_no_va",
            "Zafarrancho: no hábiles que van (excepciones)" = "excepcion",
            "Zafarrancho: ya no viven en el campamento" = "no_vive",
            "Zafarrancho: no están en catastro" = "no_catastro",
            "Dijeron que renuncian (observación)" = "renuncio",
            "Quichiuto: hábiles" = "q_habiles",
            "Quichiuto: no hábiles" = "q_nohabiles",
            "Problemas de RUN (falta / inválido / repetido)" = "run_mal",
            "Van al cupo sin teléfono" = "va_sin_tel")),
        selectizeInput("p_proy", "Proyecto", c("Zafarrancho", "Quichiuto", "Sin proyecto"), multiple = TRUE, options = list(placeholder = "Todos")),
        selectizeInput("p_camp", "Campamento", choices = NULL, multiple = TRUE, options = list(placeholder = "Todos")),
        selectizeInput("p_destino", "Destino", choices = names(PAL_DESTINO)[1:11], multiple = TRUE, options = list(placeholder = "Todos")),
        selectizeInput("p_cond", "Condición (hábil / no hábil)", choices = c("Hábil", "No hábil", "Sin determinar"),
                       multiple = TRUE, options = list(placeholder = "Todas")),
        selectInput("p_va", "¿Va al proyecto?", c("Todos" = "", "Sí", "No", "Sin definir" = "NA")),
        selectInput("p_origen", "Origen", c("Todos" = "", "Campamento", "Regular")),
        layout_columns(col_widths = c(6, 6),
          selectInput("p_catast", "En catastro", c("Todos" = "", "Sí", "No", "Sin dato" = "NA")),
          selectInput("p_vive", "Vive actualmente", c("Todos" = "", "Sí", "No", "Sin dato" = "NA"))),
        layout_columns(col_widths = c(6, 6),
          selectInput("p_subs", "Subsidio", c("Todos" = "", "Sí", "No", "Sin dato" = "NA")),
          selectInput("p_aplic", "Subsidio aplicado", c("Todos" = "", "Sí", "No", "Sin dato" = "NA"))),
        selectInput("p_tel", "Teléfono", c("Todos" = "", "Con teléfono" = "con", "Sin teléfono" = "sin")),
        selectInput("p_alert", "Alertas", c("Todas" = "", "Con alertas" = "con", "Sin alertas" = "sin")),
        selectInput("p_asist", "Asistencia a reuniones",
                    c("Todas" = "", "Asistió a alguna" = "alguna", "Nunca ha asistido" = "nunca",
                      "Asistió a la última" = "ult_si", "No asistió a la última" = "ult_no")),
        selectInput("p_runest", "Estado del RUN", c("Todos" = "", "Válido", "Sin RUN", "DV inválido", "Inválido")),
        selectInput("p_hogar", "Tipo de registro", c("Hogares y sitios" = "", "Solo hogares" = "hogar", "Solo sitios sin hogar (bodega, sede…)" = "sitio")),
        actionButton("p_limpiar", "Limpiar filtros", class = "btn-sm btn-outline-secondary")),
      card(card_header(uiOutput("p_titulo")),
           DTOutput("p_tabla"),
           div(class = "mt-2",
               downloadButton("p_dl", "Descargar resultado (Excel)", class = "btn-sm btn-outline-primary"),
               actionButton("p_nueva", "➕ Agregar familia", class = "btn-sm btn-outline-success ms-2"))),
      uiOutput("p_panel")
    )
  ),

  # ---------------------------------------------------------------- OBSERVACIONES
  nav_panel("Observaciones",
    layout_sidebar(
      sidebar = sidebar(width = 330, title = "¿Qué observaciones mostrar?",
        checkboxGroupInput("o_fuente", "Tipo de dato (fuente)",
          choices = c("Observación", "Motivo de habilidad", "Ocupación", "Alerta manual", "Alerta automática", "Bitácora / registro"),
          selected = c("Observación", "Motivo de habilidad", "Alerta manual", "Alerta automática", "Bitácora / registro")),
        selectizeInput("o_cat", "Categoría", choices = NULL, multiple = TRUE, options = list(placeholder = "Todas")),
        selectizeInput("o_camp", "Campamento", choices = NULL, multiple = TRUE, options = list(placeholder = "Todos")),
        selectInput("o_va", "Familias", c("Todas" = "", "Solo las que van al cupo de Zafarrancho" = "va", "Solo hábiles" = "hab")),
        textInput("o_txt", "Contiene el texto…"),
        p(class = "nota", "Marca solo los tipos de dato que te interesan; el filtro de categoría se ajusta solo. ",
          "Selecciona una fila para ver TODAS las observaciones de esa familia.")),
      card(card_header(uiOutput("o_titulo")), DTOutput("o_tabla"),
           downloadButton("o_dl", "Descargar (Excel)", class = "btn-sm btn-outline-primary mt-2")),
      uiOutput("o_detalle")
    )
  ),

  # ---------------------------------------------------------------- ASISTENCIA
  nav_panel("Asistencia y reuniones",
    navset_card_tab(
      nav_panel("Reuniones",
        layout_columns(col_widths = c(6, 6),
          div(DTOutput("r_tabla"),
              div(class = "mt-2",
                  actionButton("r_nueva", "➕ Nueva reunión", class = "btn-sm btn-outline-success"),
                  actionButton("r_editar", "✏️ Acta / acuerdos / datos", class = "btn-sm btn-outline-primary ms-1"),
                  actionButton("r_borrar", "🗑 Eliminar", class = "btn-sm btn-outline-danger ms-1"))),
          div(plotlyOutput("r_graf", height = 300), uiOutput("r_detalle")))
      ),
      nav_panel("Cargar asistencia (Excel)",
        layout_columns(col_widths = c(5, 7),
          div(
            h5("1. Elige la reunión y sube el Excel"),
            selectInput("a_reu", "Reunión", choices = "NUEVA"),
            fileInput("a_file", "Excel de asistencia (.xlsx)", accept = ".xlsx", buttonLabel = "Examinar…", placeholder = "Sin archivo"),
            conditionalPanel("input.a_reu == 'NUEVA'",
              p(class = "nota", "Datos de la reunión nueva (se llenan solos con la hoja 'Reunion' del archivo; puedes corregirlos):"),
              layout_columns(col_widths = c(6, 6), dateInput("a_fecha", "Fecha", value = Sys.Date(), format = "dd-mm-yyyy", language = "es"),
                             textInput("a_hora", "Hora inicio", placeholder = "18:30")),
              textInput("a_lugar", "Lugar"), selectInput("a_tipo", "Tipo", TIPOS_REUNION),
              textAreaInput("a_actividad", "Actividad", rows = 2)),
            checkboxInput("a_incluir_no", "Guardar también a los marcados 'No' (para saber quién NO vino)", TRUE),
            checkboxInput("a_tel", "Completar teléfono en la base cuando está vacío", FALSE),
            selectInput("a_estado", "Estado de la lista", c("Completa", "Parcial")),
            actionButton("a_guardar", "💾 Guardar asistencia", class = "btn-primary"),
            hr(),
            h6("¿Cómo paso el listado escaneado al formato?"),
            p(class = "nota", "1) Descarga la plantilla (o el listado imprimible). 2) Imprime, pasa la lista y escanéala. ",
              "3) Pega la foto en una IA (Claude, ChatGPT…) junto con las instrucciones de abajo y pídele el Excel. ",
              "4) Sube aquí el Excel que te devuelva."),
            downloadButton("a_dl_plantilla", "Plantilla vacía (.xlsx)", class = "btn-sm btn-outline-primary"),
            actionButton("a_copiar", "📋 Copiar instrucciones para la IA", class = "btn-sm btn-outline-secondary ms-1"),
            tags$pre(class = "prompt mt-2", PROMPT_IA)),
          div(h5("2. Revisa antes de guardar"), uiOutput("a_resumen"), DTOutput("a_prev"))
        )
      ),
      nav_panel("Imprimir listado",
        layout_columns(col_widths = c(4, 8),
          div(
            h5("Datos de la reunión"),
            selectInput("i_reu", "Tomar datos de…", choices = "NUEVA"),
            textAreaInput("i_actividad", "Actividad", rows = 3),
            layout_columns(col_widths = c(6, 6), dateInput("i_fecha", "Fecha", value = Sys.Date(), format = "dd-mm-yyyy", language = "es"),
                           textInput("i_hora", "Hora inicio", placeholder = "18:30")),
            textInput("i_lugar", "Lugar"), selectInput("i_tipo", "Tipo", TIPOS_REUNION),
            h5("¿A quiénes incluir?"),
            selectizeInput("i_camp", "Campamentos", choices = NULL, multiple = TRUE),
            radioButtons("i_crit", NULL, c("Familias que van al proyecto (cupo)" = "va",
                                           "Todas las familias hábiles" = "hab",
                                           "Todas las familias del campamento" = "todas",
                                           "Van al proyecto y nunca han asistido" = "nunca")),
            radioButtons("i_orden", "Orden", c("Apellido (A-Z)" = "apellido", "Campamento y apellido" = "campamento"), inline = TRUE),
            numericInput("i_extra", "Filas en blanco al final (personas nuevas)", 15, min = 0, max = 100),
            actionButton("i_registrar", "Registrar esta reunión en la base", class = "btn-sm btn-outline-success"),
            br(), br(),
            downloadButton("i_dl_html", "Listado para imprimir (HTML → PDF)", class = "btn-primary btn-sm"),
            br(), br(),
            downloadButton("i_dl_xlsx", "Listado en Excel", class = "btn-outline-primary btn-sm"),
            downloadButton("i_dl_plant", "Plantilla de carga (Excel)", class = "btn-outline-primary btn-sm ms-1")),
          div(uiOutput("i_resumen"), DTOutput("i_prev")))
      ),
      nav_panel("Registro rápido",
        p("Marca asistentes a mano (por ejemplo, alguien que llegó tarde o una lista corta)."),
        layout_columns(col_widths = c(4, 8),
          div(selectInput("q_reu", "Reunión", choices = NULL),
              selectizeInput("q_pers", "Personas que asistieron", choices = NULL, multiple = TRUE,
                             options = list(placeholder = "Escribe nombre o RUN…")),
              actionButton("q_guardar", "Marcar asistencia", class = "btn-primary")),
          DTOutput("q_tabla"))
      ),
      nav_panel("Asistencia por persona",
        layout_columns(col_widths = c(3, 9),
          div(selectizeInput("x_camp", "Campamento", choices = NULL, multiple = TRUE),
              checkboxInput("x_solova", "Solo familias que van al proyecto", TRUE),
              checkboxInput("x_solonunca", "Solo quienes nunca han asistido", FALSE)),
          div(DTOutput("x_tabla"), downloadButton("x_dl", "Descargar (Excel)", class = "btn-sm btn-outline-primary mt-2")))
      )
    )
  ),

  # ---------------------------------------------------------------- REGISTROS
  nav_panel("Actas y situaciones",
    layout_columns(col_widths = c(4, 8),
      card(card_header("Nuevo registro"),
        dateInput("g_fecha", "Fecha", value = Sys.Date(), format = "dd-mm-yyyy", language = "es"),
        selectInput("g_tipo", "Tipo", TIPOS_REGISTRO),
        selectizeInput("g_camp", "Campamento(s)", choices = NULL, multiple = TRUE, options = list(placeholder = "Todos / general")),
        selectizeInput("g_fam", "Familia (opcional)", choices = NULL, options = list(placeholder = "Buscar por nombre o RUN…")),
        textInput("g_titulo", "Título"),
        textAreaInput("g_detalle", "Detalle / acta / situación", rows = 6),
        layout_columns(col_widths = c(6, 6), textInput("g_resp", "Responsable"), selectInput("g_estado", "Estado", ESTADOS_REGISTRO)),
        fileInput("g_adj", "Adjuntar archivo (acta, foto, PDF…)", buttonLabel = "Examinar…", placeholder = "Sin archivo", multiple = FALSE),
        actionButton("g_guardar", "💾 Guardar registro", class = "btn-primary")),
      card(card_header("Bitácora"),
        layout_columns(col_widths = c(3, 3, 3, 3),
          selectizeInput("gf_tipo", "Tipo", choices = TIPOS_REGISTRO, multiple = TRUE, options = list(placeholder = "Todos")),
          selectizeInput("gf_camp", "Campamento", choices = NULL, multiple = TRUE, options = list(placeholder = "Todos")),
          selectizeInput("gf_estado", "Estado", choices = ESTADOS_REGISTRO, multiple = TRUE, options = list(placeholder = "Todos")),
          textInput("gf_txt", "Contiene…")),
        DTOutput("g_tabla"),
        div(class = "mt-2", actionButton("g_editar", "✏️ Editar / cambiar estado", class = "btn-sm btn-outline-primary"),
            downloadButton("g_dl", "Descargar (Excel)", class = "btn-sm btn-outline-primary ms-1"))))
  ),

  # ---------------------------------------------------------------- DATOS
  nav_panel("Datos y respaldos",
    layout_columns(col_widths = c(5, 7),
      div(
        card(card_header("Base de datos"), uiOutput("d_info"),
             div(actionButton("d_recargar", "🔄 Recargar desde el Excel", class = "btn-sm btn-outline-primary"),
                 actionButton("d_respaldo", "📦 Crear respaldo ahora", class = "btn-sm btn-outline-secondary ms-1"),
                 downloadButton("d_dl", "Descargar copia del Excel", class = "btn-sm btn-outline-secondary ms-1"))),
        card(card_header("Metas de Zafarrancho"),
             layout_columns(col_widths = c(5, 4, 3), numericInput("d_meta", "Meta (cabida total)", 142, min = 0),
                            numericInput("d_pct", "% desde campamentos", 50, min = 0, max = 100),
                            div(br(), actionButton("d_meta_g", "Guardar", class = "btn-sm btn-outline-primary")))),
        card(card_header("Calidad de datos"), DTOutput("d_calidad")),
        card(card_header("Respaldos automáticos"), DTOutput("d_respaldos"))),
      card(card_header("Historial de cambios hechos desde la app"), DTOutput("d_hist"),
           downloadButton("d_hist_dl", "Descargar (Excel)", class = "btn-sm btn-outline-primary mt-2")))
  ),
  nav_spacer(),
  if (!HOSTED) nav_item(actionButton("cerrar_app", "⏻ Cerrar visualizador", class = "btn-sm btn-outline-light"))
)

ui_sin_base <- fluidPage(
  h3("No encuentro la base de datos"),
  p("Copia el archivo ", code("Base_Datos_Tome.xlsx"), " en la misma carpeta de esta aplicación (o en su carpeta superior) y vuelve a abrirla.")
)

# ==============================================================================
#  SERVER
# ==============================================================================
server_main <- function(input, output, session) {

  # ---- Cerrar el visualizador desde la propia página
  observeEvent(input$cerrar_app, {
    showModal(modalDialog(title = "Cerrar el visualizador",
      "Se apagará la aplicación. Los cambios ya guardados quedan en el Excel. ¿Cerrar ahora?",
      footer = tagList(modalButton("Cancelar"), actionButton("cerrar_app_ok", "Sí, cerrar", class = "btn-danger")),
      easyClose = TRUE))
  })
  observeEvent(input$cerrar_app_ok, {
    removeModal()
    session$sendCustomMessage("hij_cerrado", list())
    later_stop <- function() stopApp()
    if (requireNamespace("later", quietly = TRUE)) later::later(later_stop, 1) else stopApp()
  })

  rv <- reactiveValues(db = leer_todo(DB_FILE), sel_ids = character(0), obs_sel = NULL, nonce = 0, sel_camp = NULL)
  recargar <- function() { rv$db <- leer_todo(DB_FILE); invisible() }

  fam      <- reactive(enriquecer(rv$db$familias, rv$db$asistencia, rv$db$reuniones))
  cartera  <- reactive(enriquecer_cartera(rv$db$campamentos, fam(), rv$db$parametros))
  obs_long <- reactive(construir_observaciones(rv$db, fam()))
  camps    <- reactive(sort(unique(na.omit(c(fam()$Campamento, rv$db$campamentos$Campamento)))))
  reun     <- reactive(rv$db$reuniones[order(rv$db$reuniones$Fecha, decreasing = TRUE), , drop = FALSE])
  num_param <- function(n, d) { v <- suppressWarnings(as.numeric(param_valor(rv$db, n, d))); if (is.na(v)) d else v }
  meta_cupos <- reactive(num_param("Zafarrancho_Meta_Cupos", 142))
  cabida_q   <- reactive(num_param("Quichiuto_Cabida", 31))
  pct_meta   <- reactive(num_param("Zafarrancho_Pct_Meta_Campamentos", 0.5))

  # ejecuta una escritura con manejo de errores y recarga
  guardar <- function(expr, ok = "Guardado ✔") {
    r <- tryCatch({ force(expr); TRUE }, error = function(e) {
      message("[Visualizador] Error al guardar: ", conditionMessage(e))
      showNotification(conditionMessage(e), type = "error", duration = NULL); FALSE })
    if (r) { recargar(); showNotification(ok, type = "message", duration = 4) }
    invisible(r)
  }

  # -------- listas desplegables que dependen de la base
  observeEvent(list(fam(), cartera()), {
    cs <- camps(); ct <- cartera()
    for (id in c("p_camp", "o_camp", "x_camp", "g_camp", "gf_camp", "z_camp"))
      updateSelectizeInput(session, id, choices = cs, selected = isolate(input[[id]]))
    updateSelectizeInput(session, "i_camp", choices = cs,
                         selected = if (length(isolate(input$i_camp))) isolate(input$i_camp) else intersect(ct$Campamento[ct$Gestion == "Trabajando"], cs))
    updateSelectizeInput(session, "c_estrategia", choices = sort(unique(na.omit(ct$Estrategia_Vigente))), selected = isolate(input$c_estrategia))
    updateSelectizeInput(session, "c_alin", choices = sort(unique(na.omit(ct$Alineacion))), selected = isolate(input$c_alin))
    updateSelectizeInput(session, "c_comuna", choices = sort(unique(na.omit(ct$Comuna))), selected = isolate(input$c_comuna))
    updateSelectInput(session, "m_camp", choices = c("Toda la comuna", ct$Campamento[order(ct$Campamento)]), selected = isolate(input$m_camp))
    updateSelectizeInput(session, "q_tipo", choices = sort(unique(na.omit(fam()$Tipo_Sitio[fam()$Proyecto == "Quichiuto"]))), selected = isolate(input$q_tipo))
    updateNumericInput(session, "d_meta", value = meta_cupos())
    updateNumericInput(session, "d_pct", value = round(100 * pct_meta()))
  })

  # ============================================================ RESUMEN
  output$res_cartera_kpis <- renderUI({
    ct <- cartera(); f <- fam()
    n <- function(g) sum(ct$Gestion == g)
    layout_columns(col_widths = c(2, 2, 2, 2, 2, 2),
      kpi("Campamentos en la cartera", nrow(ct), paste(sum(ct$Comuna == "Tomé", na.rm = TRUE), "en Tomé"), "#1F4E79"),
      kpi("Trabajando", n("Trabajando"), "los que sacamos adelante", PAL_GESTION[["Trabajando"]]),
      kpi("En evaluación", n("En evaluación"), "por decidir", PAL_GESTION[["En evaluación"]]),
      kpi("Deben salir", n("Debe salir"), "estrategia ≠ familias", PAL_GESTION[["Debe salir"]]),
      kpi("Derivar a otra unidad", n("Derivar a otra unidad"), "sin más gestión nuestra", PAL_GESTION[["Derivar a otra unidad"]]),
      kpi("Sin definir", n("Sin definir"), "falta decidir", PAL_GESTION[["Sin definir"]]))
  })
  output$res_cartera <- renderPlotly(barras_cartera(cartera()))
  output$res_cupos <- renderUI({
    f <- fam(); z <- f[f$Proyecto == "Zafarrancho", ]
    cupos <- sum(z$Cupo_Final == "Sí"); meta <- meta_cupos(); mc <- round(meta * pct_meta())
    tagList(barra_progreso(cupos, meta, "Cupos totales de Zafarrancho"),
            barra_progreso(sum(z$Cupo_Final == "Sí" & z$Origen == "Campamento"), mc, "…desde campamentos"),
            barra_progreso(sum(z$Cupo_Final == "Sí" & z$Origen == "Regular"), meta - mc, "…desde familias regulares"))
  })
  output$res_quichiuto <- renderUI({
    q <- fam()[fam()$Proyecto == "Quichiuto", ]
    tagList(h6("Caleta Quichiuto"),
            p(sum(q$Es_Hogar), " hogares (cabida ", cabida_q(), "): ", strong(sum(q$Es_Hogar & q$Habil %in% "Sí")), " hábiles · ",
              strong(sum(q$Es_Hogar & q$Habil %in% "No")), " no hábiles · ", sum(!q$Es_Hogar), " sitios sin hogar (bodega, sede, taller…)"))
  })
  output$res_barras <- renderPlotly(barras_destino(fam(), porcentaje = identical(input$res_modo, "p")))
  output$res_asist <- renderPlotly(barras_asistencia(rv$db$asistencia, rv$db$reuniones))
  output$res_tabla <- renderDT({
    f <- fam()
    t <- f |> group_by(Campamento = Campamento_f, Proyecto) |>
      summarise(Registros = n(), Hogares = sum(Es_Hogar), `Hábiles` = sum(Habil %in% "Sí"), `No hábiles` = sum(Habil %in% "No"),
                `Cupo Zafarrancho` = sum(Cupo_Final == "Sí"), `Por revisar` = sum(Destino == "Por revisar (datos incompletos)"),
                `Con alertas` = sum(Tiene_Alertas), `Asistió última` = sum(Asistio_Ultima), .groups = "drop") |> arrange(desc(Registros))
    tabla_dt(t, paginas = 15)
  })

  # ============================================================ CARTERA
  output$cart_grupos <- renderUI({
    ct <- cartera()
    cols <- lapply(GESTIONES, function(g) {
      d <- ct[ct$Gestion == g, ]
      div(class = "grupo-card", style = paste0("border-top:5px solid ", PAL_GESTION[[g]]),
        h6(paste0(g, " (", nrow(d), ")")),
        if (!nrow(d)) p(class = "nota", "—") else tagList(lapply(seq_len(nrow(d)), function(i) {
          hog <- if (d$Hogares_Base[i] > 0) d$Hogares_Base[i] else if (is.na(d$Hogares_Catastro[i])) "?" else d$Hogares_Catastro[i]
          div(style = "font-size:.88rem", strong(d$Campamento[i]), " ",
              span(class = "nota", paste0(if (is.na(d$Proyecto[i])) "" else paste0("· ", d$Proyecto[i], " "), "· ", hog, " hog.")))
        })))
    })
    do.call(layout_column_wrap, c(list(width = 1 / 5), cols))
  })

  c_df <- reactive({
    ct <- cartera()
    q <- norm_txt(input$c_txt %||% "")
    if (nzchar(q)) for (w in strsplit(q, " ")[[1]]) ct <- ct[grepl(w, ct$.busqueda, fixed = TRUE), ]
    if (length(input$c_gestion)) ct <- ct[ct$Gestion %in% input$c_gestion, ]
    if (length(input$c_proyecto)) ct <- ct[ifelse(is.na(ct$Proyecto), "(ninguno)", ct$Proyecto) %in% input$c_proyecto, ]
    if (length(input$c_estrategia)) ct <- ct[ct$Estrategia_Vigente %in% input$c_estrategia, ]
    if (length(input$c_alin)) ct <- ct[ct$Alineacion %in% input$c_alin, ]
    if (length(input$c_comuna)) ct <- ct[ct$Comuna %in% input$c_comuna, ]
    ct
  })
  output$c_titulo <- renderUI(paste0("Campamentos (", nrow(c_df()), " de ", nrow(cartera()), ")"))
  c_tabla_df <- reactive({
    d <- c_df()
    data.frame(Campamento = d$Campamento, Folio = d$Folio, Comuna = d$Comuna, Proyecto = d$Proyecto, `Gestión` = d$Gestion,
               `Estrategia vigente` = d$Estrategia_Vigente, `Alineación` = d$Alineacion, Situación = d$Situacion,
               Propiedad = d$Propiedad, Propietario = d$Propietario,
               `Hog. catastro` = d$Hogares_Catastro, `Hog. censo` = d$Hogares_Censo, `Hog. en base` = d$Hogares_Base,
               `Hábiles` = d$Habiles, `Cupos Zaf.` = d$Cupos, `Unidad destino` = d$Unidad_Destino,
               `Próxima acción` = d$Proxima_Accion, Fecha = d$Fecha_Proxima_Accion, check.names = FALSE, stringsAsFactors = FALSE)
  })
  output$c_tabla <- renderDT({
    d <- c_tabla_df()
    sel <- which(d$Campamento %in% isolate(rv$sel_camp))
    dt <- tabla_dt(d, sel = list(mode = "single", target = "row", selected = sel), paginas = 15)
    DT::formatStyle(dt, "Gestión", backgroundColor = DT::styleEqual(names(PAL_GESTION), unname(PAL_GESTION)), color = "white")
  })
  observeEvent(input$c_tabla_rows_selected, ignoreNULL = FALSE, { rv$sel_camp <- c_tabla_df()$Campamento[input$c_tabla_rows_selected] })
  output$c_dl <- downloadHandler(filename = function() paste0("Cartera_campamentos_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
                                 content = function(file) { d <- cartera(); openxlsx::write.xlsx(d[, !names(d) %in% c(".busqueda")], file) })

  sel_camp <- reactive({ k <- rv$sel_camp; if (length(k) != 1) return(NULL); d <- cartera(); r <- d[d$Campamento == k, ]; if (nrow(r)) r[1, ] else NULL })
  output$c_panel <- renderUI({
    r <- sel_camp()
    if (is.null(r)) return(card(p(class = "nota", "Selecciona un campamento de la tabla para decidir su gestión, corregir sus datos (propietario, hogares, estrategia…) y registrar la próxima acción.")))
    num <- function(x) if (is.null(x) || is.na(x)) NA else x
    card(card_header(tagList(strong(r$Campamento), " · folio ", r$Folio, " · ", r$Comuna, " · ", chip_gestion(r$Gestion),
                             if (!is.na(r$Situacion)) span(class = "badge text-bg-danger ms-2", r$Situacion))),
      navset_tab(
        nav_panel("Gestión",
          layout_columns(col_widths = c(4, 4, 4),
            div(selectInput("c_f_gestion", "Gestión", GESTIONES, selected = r$Gestion),
                selectInput("c_f_proyecto", "Proyecto vinculado", c("(ninguno)", "Zafarrancho", "Quichiuto"), selected = r$Proyecto %||% "(ninguno)"),
                textInput("c_f_prioridad", "Prioridad (alta / media / baja)", r$Prioridad %||% "")),
            div(textInput("c_f_unidad", "Unidad / institución a la que se deriva", r$Unidad_Destino %||% ""),
                textInput("c_f_resp", "Responsable", r$Responsable %||% ""),
                textInput("c_f_accion", "Próxima acción", r$Proxima_Accion %||% "")),
            div(dateInput("c_f_fecha", "Fecha de la próxima acción", value = if (is.na(parse_fecha(r$Fecha_Proxima_Accion))) NA else parse_fecha(r$Fecha_Proxima_Accion),
                          format = "dd-mm-yyyy", language = "es"),
                textInput("c_f_situacion", "Situación actual (ej: Desalojado, Con presencia, Sin presencia)", r$Situacion %||% ""))),
          textAreaInput("c_f_motivo_gestion", "¿Por qué esta gestión? (motivo / criterio)", r$Motivo_Gestion %||% "", rows = 3, width = "100%"),
          textAreaInput("c_f_obs", "Observaciones del campamento", r$Observaciones %||% "", rows = 3, width = "100%")),
        nav_panel("Datos del campamento y terreno (editables)",
          p(class = "nota", "Los valores vienen del CNC o de la base; corrígelos aquí cuando sepas que están errados. Cada cambio queda en el historial."),
          layout_columns(col_widths = c(3, 3, 3, 3),
            div(textInput("c_f_nombre_cnc", "Nombre oficial (CNC)", r$Nombre_CNC %||% ""),
                textInput("c_f_folio", "Folio CNC", r$Folio %||% ""),
                textInput("c_f_comuna", "Comuna", r$Comuna %||% "")),
            div(textInput("c_f_estado_cnc", "Estado CNC", r$Estado_CNC %||% ""),
                textInput("c_f_ingreso_cnc", "Ingreso al catastro", r$Ingreso_CNC %||% ""),
                numericInput("c_f_sup", "Superficie (ha)", num(r$Superficie_ha), min = 0, step = 0.001)),
            div(numericInput("c_f_hcat", "Hogares según catastro CNC", num(r$Hogares_Catastro), min = 0),
                numericInput("c_f_hcen", "Hogares según censo CNC", num(r$Hogares_Censo), min = 0),
                p(class = "nota", paste0("Hogares en la base de familias: ", r$Hogares_Base))),
            div(textInput("c_f_estr_cnc", "Estrategia según CNC", r$Estrategia_CNC %||% ""),
                textInput("c_f_estr_propia", "Estrategia propia (anula la del CNC)", r$Estrategia_Propia %||% "", placeholder = "ej: RELOCALIZACIÓN"),
                selectInput("c_f_usar_cnc", "¿Usar datos del CNC para comparar?", c("Sí", "No"), selected = if (toupper(r$Usar_CNC %||% "") %in% c("NO", "N")) "No" else "Sí"))),
          tags$hr(),
          h6("Propiedad del terreno"),
          layout_columns(col_widths = c(3, 5, 4),
            textInput("c_f_propiedad", "Tipo de propiedad (PRIVADO / MUNICIPAL / FISCAL…)", r$Propiedad %||% ""),
            textInput("c_f_propietario", "Propietario(s)", r$Propietario %||% "", placeholder = "nombre del dueño, empresa, municipalidad…"),
            textInput("c_f_rol", "Rol de avalúo / predio", r$Rol_Predio %||% "")),
          textInput("c_f_fuente", "Fuente / respaldo de estos datos", r$Fuente_Datos %||% "", placeholder = "ej: Conservador de Bienes Raíces 10-2026, visita en terreno…", width = "100%"))),
      layout_columns(col_widths = c(8, 4),
        textInput("c_f_motivo", "Motivo del cambio (queda en el historial)", "", placeholder = "ej: reunión con SERVIU 12-12 / dato confirmado en terreno"),
        div(br(), actionButton("c_f_guardar", "💾 Guardar", class = "btn-primary"))),
      div(class = "nota", paste0("Estrategia del proyecto: ", r$Estrategia_Proyecto %||% "—", " · Alineación: ", r$Alineacion)),
      if (!is.na(r$Alineacion) && grepl("Distinta", r$Alineacion))
        div(class = "alerta-ficha mt-2", paste0("⚠ La estrategia del proyecto (", r$Estrategia_Proyecto, ") es distinta a la del CNC (", r$Estrategia_CNC, ")."))
    )
  })
  observeEvent(input$c_f_guardar, {
    r <- sel_camp(); req(r)
    motivo <- if (nzchar(trimws(input$c_f_motivo %||% ""))) input$c_f_motivo else "Edición manual"
    fecha <- if (length(input$c_f_fecha) && !is.na(input$c_f_fecha)) format(input$c_f_fecha) else NA_character_
    numtxt <- function(x) if (is.null(x) || is.na(x)) NA_character_ else as.character(x)
    nuevos <- list(Gestion = input$c_f_gestion, Proyecto = if (identical(input$c_f_proyecto, "(ninguno)")) NA_character_ else input$c_f_proyecto,
                   Prioridad = input$c_f_prioridad, Unidad_Destino = input$c_f_unidad, Responsable = input$c_f_resp,
                   Proxima_Accion = input$c_f_accion, Fecha_Proxima_Accion = fecha, Situacion = input$c_f_situacion,
                   Motivo_Gestion = input$c_f_motivo_gestion, Observaciones = input$c_f_obs,
                   Nombre_CNC = input$c_f_nombre_cnc, Folio = input$c_f_folio, Comuna = input$c_f_comuna, Estado_CNC = input$c_f_estado_cnc,
                   Ingreso_CNC = input$c_f_ingreso_cnc, Superficie_ha = numtxt(input$c_f_sup),
                   Hogares_Catastro = numtxt(input$c_f_hcat), Hogares_Censo = numtxt(input$c_f_hcen),
                   Estrategia_CNC = input$c_f_estr_cnc, Estrategia_Propia = input$c_f_estr_propia,
                   Usar_CNC = if (identical(input$c_f_usar_cnc, "No")) "No" else NA_character_,
                   Propiedad = input$c_f_propiedad, Propietario = input$c_f_propietario, Rol_Predio = input$c_f_rol, Fuente_Datos = input$c_f_fuente)
    cc <- dplyr::bind_rows(lapply(names(nuevos), function(k) {
      if (is.null(nuevos[[k]])) return(NULL)                   # pestaña no abierta: no se toca
      a <- vacio_a_na(as.character(r[[k]])); n <- vacio_a_na(as.character(nuevos[[k]]))
      if (k %in% c("Superficie_ha", "Hogares_Catastro", "Hogares_Censo") && !is.na(a) && !is.na(n)) { if (isTRUE(all.equal(as.numeric(a), as.numeric(n)))) return(NULL) }
      if (k == "Folio" && !is.na(a) && !is.na(n) && isTRUE(all.equal(suppressWarnings(as.numeric(a)), suppressWarnings(as.numeric(n))))) return(NULL)
      if (identical(a, n)) return(NULL)
      data.frame(Campamento = r$Campamento, Nombre = r$Campamento, Campo = k, Anterior = a, Nuevo = n, Motivo = motivo, stringsAsFactors = FALSE)
    }))
    if (is.null(cc) || !nrow(cc)) { showNotification("No hay cambios que guardar.", type = "warning"); return() }
    guardar(guardar_cambios_campamentos(DB_FILE, cc), paste0("Guardados ", nrow(cc), " cambio(s) ✔"))
  })
  observeEvent(input$c_nuevo, {
    showModal(modalDialog(title = "Agregar campamento a la cartera", easyClose = FALSE,
      textInput("cn_nombre", "Nombre del campamento"),
      layout_columns(col_widths = c(6, 6), textInput("cn_comuna", "Comuna", "Tomé"), textInput("cn_folio", "Folio CNC (si tiene)")),
      layout_columns(col_widths = c(6, 6), selectInput("cn_proyecto", "Proyecto vinculado", c("(ninguno)", "Zafarrancho", "Quichiuto")),
                     selectInput("cn_gestion", "Gestión", GESTIONES, selected = "Sin definir")),
      footer = tagList(modalButton("Cancelar"), actionButton("cn_ok", "Agregar", class = "btn-primary"))))
  })
  observeEvent(input$cn_ok, {
    req(nzchar(trimws(input$cn_nombre)))
    if (trimws(input$cn_nombre) %in% rv$db$campamentos$Campamento) { showNotification("Ya existe un campamento con ese nombre.", type = "error"); return() }
    v <- list(Campamento = trimws(input$cn_nombre), Comuna = trimws(input$cn_comuna), Folio = trimws(input$cn_folio),
              Proyecto = if (input$cn_proyecto == "(ninguno)") "" else input$cn_proyecto, Gestion = input$cn_gestion)
    removeModal()
    if (guardar(agregar_campamento(DB_FILE, v), "Campamento agregado ✔")) rv$sel_camp <- v$Campamento
  })

  # ============================================================ MAPA
  pal_dinamica <- function(vals) { u <- sort(unique(na.omit(vals))); setNames(rep_len(PAL_CAMPS, length(u)), u) }
  ley <- function(pal) unname(Map(function(c, l) list(color = c, label = l), unname(pal), names(pal)))
  html_esc <- function(x) htmltools::htmlEscape(ifelse(is.na(x), "—", as.character(x)))

  mapa_payload <- reactive({
    ct <- cartera(); f <- fam()
    sel <- input$m_camp %||% "Toda la comuna"; una <- sel != "Toda la comuna"
    capas <- input$m_capas
    leyenda <- list()
    # ---- campamentos (polígonos CNC)
    camps <- list()
    if ("camps" %in% capas && !is.null(CNC)) {
      modo <- input$m_col_camp %||% "Gestión"
      val <- switch(modo, "Gestión" = ct$Gestion, "Proyecto" = ifelse(is.na(ct$Proyecto), "Sin proyecto", ct$Proyecto),
                    "Estrategia" = ct$Estrategia_Vigente, "Alineación" = ct$Alineacion)
      pal <- switch(modo, "Gestión" = PAL_GESTION, "Proyecto" = PAL_PROYECTO, "Estrategia" = pal_dinamica(val),
                    "Alineación" = c("Alineada con CNC" = "#1b9e77", "Distinta a la del CNC ⚠" = "#d95f02", "No se compara (se ignora el CNC)" = "#7570b3", "Sin proyecto vinculado" = "#8d99ae",
                                     "Estrategia del proyecto sin definir" = "#8d99ae", "Sin estrategia en CNC" = "#8d99ae"))
      leyenda <- c(leyenda, ley(pal[names(pal) %in% val]))
      for (i in seq_len(nrow(ct))) {
        k <- match(as.character(ct$Folio[i]), as.character(CNC$Folio))
        if (is.na(k)) next
        if (una && ct$Campamento[i] != sel) next
        m <- CNC$coords[[k]]
        col <- unname(pal[val[i]]); if (is.na(col)) col <- "#8d99ae"
        hog <- paste0("catastro ", ct$Hogares_Catastro[i] %||% "—", " · censo ", ct$Hogares_Censo[i] %||% "—", " · en base ", ct$Hogares_Base[i])
        camps[[length(camps) + 1]] <- list(
          coords = lapply(seq_len(nrow(m)), function(j) c(m[j, "lat"], m[j, "lng"])), color = col,
          tip = ct$Campamento[i], centro = c(mean(m[, "lat"]), mean(m[, "lng"])),
          etiqueta = if (isTRUE(input$m_etq) && !una) ct$Campamento[i] else NULL,
          popup = paste0("<b>", html_esc(ct$Campamento[i]), "</b> <small>(folio ", html_esc(ct$Folio[i]), ")</small><br>",
                         "Gestión: <b>", html_esc(ct$Gestion[i]), "</b><br>Proyecto: ", html_esc(ct$Proyecto[i]), "<br>",
                         "Estrategia: ", html_esc(ct$Estrategia_Vigente[i]), if (!is.na(ct$Estrategia_Propia[i])) " (propia)" else " (CNC)", "<br>Alineación: ", html_esc(ct$Alineacion[i]), "<br>",
                         if (!is.na(ct$Situacion[i])) paste0("Situación: <b>", html_esc(ct$Situacion[i]), "</b><br>") else "",
                         "Propietario: ", html_esc(ct$Propietario[i]), " (", html_esc(ct$Propiedad[i]), ")<br>",
                         "Hogares: ", hog, "<br>Estado CNC: ", html_esc(ct$Estado_CNC[i]), "<br>Propiedad: ", html_esc(ct$Propiedad[i]),
                         if (!is.na(ct$Unidad_Destino[i])) paste0("<br>Unidad destino: ", html_esc(ct$Unidad_Destino[i])) else ""))
      }
    }
    # ---- sitios (KMZ)
    sitios <- list()
    if ("sitios" %in% capas && !is.null(MAPAS_SITIOS)) {
      modo <- input$m_col_sitio %||% "Condición"
      P <- MAPAS_SITIOS
      if (una) P <- P[P$Campamento %in% sel, ]
      ff <- f[!is.na(f$Sitio) & !is.na(f$Campamento), ]
      ff$estado <- switch(modo, "Condición" = ff$Condicion, "Destino" = ff$Destino, "Ocupación" = ff$Categoria_Ocup,
        "Asistencia" = ifelse(ff$Asistio_Ultima, "Asistió a la última reunión", ifelse(ff$N_Asistencias > 0, "Asistió a otra reunión", "No ha asistido")))
      pal <- switch(modo, "Condición" = PAL_HABIL, "Destino" = PAL_DESTINO, "Ocupación" = PAL_OCUP, "Asistencia" = PAL_ASIST)
      pal[["Sin familia registrada"]] <- "#d9d9d9"
      usados <- character(0)
      for (i in seq_len(nrow(P))) {
        d <- ff[ff$Campamento == P$Campamento[i] & ff$Sitio == P$Sitio[i], ]
        est <- if (nrow(d)) d$estado[order(match(d$estado, names(pal)))][1] else "Sin familia registrada"
        col <- unname(pal[est]); if (is.na(col)) col <- "#8d99ae"
        usados <- union(usados, est)
        fams <- if (!nrow(d)) "<i>Sin familia registrada en la base</i>" else paste(vapply(seq_len(nrow(d)), function(j)
          paste0("<b>", html_esc(d$Nombre[j]), "</b><br>", if (is.na(d$RUN_fmt[j])) "<i>sin RUN</i>" else d$RUN_fmt[j],
                 "<br>", html_esc(d$Condicion[j]), " · ", html_esc(d$Destino[j]),
                 if (!is.na(d$Ocupacion_Principal[j])) paste0("<br>Ocupación: ", html_esc(d$Ocupacion_Principal[j])) else "",
                 if (!is.na(d$Motivo_No_Habil[j])) paste0("<br>Motivo: ", html_esc(d$Motivo_No_Habil[j])) else "",
                 if (!is.na(d$Tipo_Sitio[j]) && d$Tipo_Sitio[j] != "Vivienda") paste0("<br>Tipo: ", html_esc(d$Tipo_Sitio[j])) else ""), character(1)),
          collapse = "<hr style='margin:3px 0'>")
        m <- P$coords[[i]]
        sitios[[length(sitios) + 1]] <- list(
          coords = lapply(seq_len(nrow(m)), function(j) c(m[j, "lat"], m[j, "lng"])), color = col,
          tip = paste0(P$Campamento[i], " · ", P$Etiqueta[i], if (!is.na(P$Nota[i])) paste0(" (", P$Nota[i], ")") else ""),
          centro = c(P$lat_c[i], P$lng_c[i]), etq = if (isTRUE(input$m_etq) && una) P$Sitio[i] else NULL,
          popup = paste0("<b>", html_esc(P$Campamento[i]), " · ", html_esc(P$Etiqueta[i]), "</b>",
                         if (!is.na(P$Nota[i])) paste0(" <i>(", html_esc(P$Nota[i]), ")</i>") else "", "<hr style='margin:4px 0'>", fams))
      }
      leyenda <- c(leyenda, if (length(camps)) list(list(color = "#ffffff", label = "— Sitios —")) else NULL, ley(pal[names(pal) %in% usados]))
    }
    list(base = input$m_base %||% "sat", camps = camps, sitios = sitios, leyenda = leyenda, maxZoom = if (una) 20 else 15)
  })
  observe({
    req(input$nav == "Mapa")
    session$sendCustomMessage("tome_map", mapa_payload())
  })
  output$m_info <- renderUI({
    p <- mapa_payload()
    div(class = "nota", paste0(length(p$camps), " campamentos y ", length(p$sitios), " sitios dibujados."),
        if (is.null(CNC)) div(style = "color:#d95f02", "No encontré el archivo CNC_Campamentos_Tome.geojson en la carpeta 'mapas'."))
  })
  output$m_sin_mapa <- renderDT({
    f <- fam(); P <- MAPAS_SITIOS
    if (is.null(P)) return(tabla_dt(data.frame(Aviso = "No hay KMZ/KML en la carpeta 'mapas'.")))
    con_mapa <- unique(P$Campamento)
    a <- f[!is.na(f$Sitio) & f$Campamento %in% con_mapa & f$Es_Hogar, ]
    a <- a[!paste(a$Campamento, a$Sitio) %in% paste(P$Campamento, P$Sitio), ]
    t1 <- if (nrow(a)) data.frame(Caso = "Familia con sitio que no está en el mapa", Campamento = a$Campamento, Sitio = a$Sitio, Detalle = a$Nombre) else NULL
    b <- P[!paste(P$Campamento, P$Sitio) %in% paste(f$Campamento, f$Sitio), ]
    t2 <- if (nrow(b)) data.frame(Caso = "Sitio del mapa sin familia en la base", Campamento = b$Campamento, Sitio = b$Sitio,
                                  Detalle = ifelse(is.na(b$Nota), "", b$Nota)) else NULL
    sin_sitio <- f[is.na(f$Sitio) & f$Campamento %in% con_mapa & f$Es_Hogar, ]
    t3 <- if (nrow(sin_sitio)) data.frame(Caso = "Familia del campamento sin n° de sitio", Campamento = sin_sitio$Campamento, Sitio = NA_character_, Detalle = sin_sitio$Nombre) else NULL
    tabla_dt(rbind(t1, t2, t3) %||% data.frame(Aviso = "Todo coincide."), paginas = 10)
  })

  # ============================================================ ZAFARRANCHO
  fam_z <- reactive({
    f <- fam(); f <- f[f$Proyecto == "Zafarrancho" & f$Es_Hogar, ]
    if (length(input$z_camp)) f <- f[f$Campamento %in% input$z_camp | (isTRUE(input$z_reg) & f$Origen == "Regular"), ]
    if (!isTRUE(input$z_reg)) f <- f[f$Origen != "Regular", ]
    f
  })
  output$z_kpis <- renderUI({
    z <- fam()[fam()$Proyecto == "Zafarrancho" & fam()$Es_Hogar, ]; camp <- z[z$Origen == "Campamento", ]
    meta <- meta_cupos(); mc <- round(meta * pct_meta())
    layout_columns(col_widths = c(2, 2, 2, 2, 2, 2),
      kpi("Familias en la base", nrow(z), paste(nrow(camp), "de campamentos · ", sum(z$Origen == "Regular"), "regulares"), "#4e79a7"),
      kpi("Cupos", paste0(sum(z$Cupo_Final == "Sí"), " / ", meta), "total del proyecto", "#0b6e4f"),
      kpi("Cupos de campamentos", paste0(sum(camp$Cupo_Final == "Sí"), " / ", mc), paste0("meta ", round(100 * pct_meta()), "%"), "#1b9e77"),
      kpi("Hábiles", sum(camp$Habil %in% "Sí"), paste(sum(camp$Habil %in% "No"), "no hábiles"), "#e6ab02"),
      kpi("Potencial", sum(camp$Habil %in% "Sí" & !camp$Aplicado %in% "Sí"), "hábiles sin subsidio aplicado", "#7570b3"),
      kpi("Por revisar", sum(z$Nodo_Final == "Revisar"), "embudo incompleto", "#d95f02"))
  })
  output$z_sankey <- renderPlotly({
    f <- fam_z()
    sankey_zafarrancho(f, subtitulo = paste0(nrow(f), " familias · ", sum(f$Cupo_Final == "Sí"), " con cupo en Zafarrancho"))
  })
  tabla_resumen_z <- reactive({
    z <- fam()[fam()$Proyecto == "Zafarrancho" & fam()$Es_Hogar, ]
    camp <- z[z$Origen == "Campamento", ]
    por <- camp |> group_by(Campamento) |>
      summarise(Total = n(), `Hábiles` = sum(Habil %in% "Sí"), `No hábiles` = sum(Habil %in% "No"), `Suscritas (cupo)` = sum(Cupo_Final == "Sí"),
                Potencial = sum(Habil %in% "Sí" & !Aplicado %in% "Sí"), .groups = "drop") |> arrange(desc(Total))
    sub <- data.frame(Campamento = "SUBTOTAL CAMPAMENTOS", Total = sum(por$Total), `Hábiles` = sum(por$`Hábiles`), `No hábiles` = sum(por$`No hábiles`),
                      `Suscritas (cupo)` = sum(por$`Suscritas (cupo)`), Potencial = sum(por$Potencial), check.names = FALSE)
    reg <- z[z$Origen == "Regular", ]
    r <- data.frame(Campamento = "Familias regulares", Total = nrow(reg), `Hábiles` = nrow(reg), `No hábiles` = 0L,
                    `Suscritas (cupo)` = sum(reg$Cupo_Final == "Sí"), Potencial = 0L, check.names = FALSE)
    tot <- data.frame(Campamento = "TOTAL GENERAL", Total = sub$Total + r$Total, `Hábiles` = sub$`Hábiles` + r$`Hábiles`,
                      `No hábiles` = sub$`No hábiles`, `Suscritas (cupo)` = sub$`Suscritas (cupo)` + r$`Suscritas (cupo)`,
                      Potencial = sub$Potencial, check.names = FALSE)
    dplyr::bind_rows(as.data.frame(por, check.names = FALSE), sub, r, tot)
  })
  output$z_tabla <- renderDT(tabla_dt(tabla_resumen_z(), paginas = 15))
  output$z_dl <- downloadHandler(filename = function() paste0("Tabla_Resumen_Zafarrancho_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
                                 content = function(file) openxlsx::write.xlsx(tabla_resumen_z(), file))
  output$z_nodos <- renderDT({
    f <- fam_z(); t <- as.data.frame.matrix(table(Nodo = f$Nodo_Final, Campamento = f$Campamento_f))
    t$Total <- rowSums(t); t <- cbind(Nodo = rownames(t), t); t <- t[order(-t$Total), ]
    tabla_dt(t, paginas = 15)
  })
  output$z_dl_compat <- downloadHandler(filename = function() paste0("Base_Datos_Proyecto_desde_visualizador_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
    content = function(file) {
      z <- fam()[fam()$Proyecto == "Zafarrancho" & fam()$Es_Hogar, ]
      fa <- data.frame(ID_Familia = z$ID_Jefe_Hogar, `Nombre ` = z$Nombre, RUN = z$RUN, Origen = z$Origen, Campamento = z$Campamento, Comuna = z$Comuna,
                       En_Catastro = z$En_Catastro, Vive_Actualmente = z$Vive_Actualmente, Habil = z$Habil, Subsidio = z$Subsidio,
                       Aplicado = z$Aplicado, Va_Al_Proyecto = z$Va_Al_Proyecto, Nodo_Final = z$Nodo_Final, Cupo_Final = z$Cupo_Final,
                       `OBSERVACIÓN` = z$Observaciones, check.names = FALSE, stringsAsFactors = FALSE)
      ct <- cartera(); ct <- ct[ct$Proyecto %in% "Zafarrancho", ]
      ca <- unique(rbind(data.frame(Campamento = ct$Campamento, Comuna = ct$Comuna, stringsAsFactors = FALSE),
                         unique(data.frame(Campamento = z$Campamento[!is.na(z$Campamento)], Comuna = z$Comuna[!is.na(z$Campamento)], stringsAsFactors = FALSE))))
      pa <- data.frame(a = c("PARÁMETROS DEL PROYECTO", NA, "Parámetro", "Meta_Cupos_Totales", "Pct_Meta_Campamentos"),
                       b = c(NA, NA, "Valor", meta_cupos(), pct_meta()), c = c(NA, NA, "Descripción", "Cabida total del proyecto", "% de cupos desde campamentos"))
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "Parametros"); openxlsx::writeData(wb, "Parametros", pa, colNames = FALSE)
      openxlsx::addWorksheet(wb, "Campamentos"); openxlsx::writeData(wb, "Campamentos", ca)
      openxlsx::addWorksheet(wb, "Familias"); openxlsx::writeData(wb, "Familias", fa)
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    })

  # ============================================================ QUICHIUTO
  fam_q <- reactive(fam()[fam()$Proyecto == "Quichiuto", ])
  output$q_kpis <- renderUI({
    q <- fam_q(); h <- q[q$Es_Hogar, ]
    layout_columns(col_widths = c(2, 2, 2, 2, 2, 2),
      kpi("Sitios levantados", nrow(q), "polígonos del mapa", "#2a9d8f"),
      kpi("Hogares / cabida", paste0(nrow(h), " / ", cabida_q()),
          if (nrow(h) == cabida_q()) "calza con la cabida del proyecto" else paste0(if (nrow(h) > cabida_q()) "sobran " else "faltan ", abs(nrow(h) - cabida_q()), " respecto de la cabida"),
          if (nrow(h) == cabida_q()) "#1b9e77" else "#d95f02"),
      kpi("Hábiles", sum(h$Habil %in% "Sí"), paste0(round(100 * mean(h$Habil %in% "Sí")), "% de los hogares"), "#1b9e77"),
      kpi("No hábiles", sum(h$Habil %in% "No"), "con motivo registrado", "#d95f02"),
      kpi("Trabajan del mar", sum(h$Categoria_Ocup == "Trabaja del mar"), paste(sum(h$Categoria_Ocup == "Pensionado/a"), "pensionados/as"), "#56B4E9"),
      kpi("Sin determinar", sum(h$Habil %in% NA), "falta factibilización", "#8d99ae"))
  })
  q_tabla_df <- reactive({
    q <- fam_q()
    if (length(input$q_tipo)) q <- q[q$Tipo_Sitio %in% input$q_tipo, ]
    if (length(input$q_hab)) q <- q[q$Condicion %in% input$q_hab, ]
    if (length(input$q_ocup)) q <- q[q$Categoria_Ocup %in% input$q_ocup, ]
    q <- q[order(suppressWarnings(as.integer(q$Sitio))), ]
    data.frame(Sitio = q$Sitio, Tipo = q$Tipo_Sitio, Nombre = q$Nombre, RUN = q$RUN_fmt, Edad = q$Edad, `Condición` = q$Condicion,
               Motivo = q$Motivo_No_Habil, Ocupantes = q$Integrantes_Hogar, `Ocupación` = q$Ocupacion_Principal,
               Categoría = q$Categoria_Ocup, Observaciones = q$Observaciones, check.names = FALSE, stringsAsFactors = FALSE)
  })
  output$qs_tabla <- renderDT(tabla_dt(q_tabla_df(), paginas = 15))
  output$q_dl <- downloadHandler(filename = function() paste0("Quichiuto_sitios_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
                                 content = function(file) openxlsx::write.xlsx(q_tabla_df(), file))
  output$q_graf <- renderPlotly({
    h <- fam_q(); h <- h[h$Es_Hogar, ]
    if (!nrow(h)) return(plot_vacio("Sin datos"))
    d <- h |> count(`Ocupación` = Categoria_Ocup, `Condición` = Condicion)
    plot_ly(d, x = ~`Ocupación`, y = ~n, color = ~`Condición`, colors = PAL_HABIL, type = "bar") |>
      layout(barmode = "stack", xaxis = list(title = ""), yaxis = list(title = "Hogares"), legend = list(orientation = "h", y = -0.3))
  })
  output$q_cuadra <- renderDT({
    q <- fam_q(); h <- q[q$Es_Hogar, ]; ct <- cartera(); fi <- rv$db$ficha
    cq <- ct[ct$Campamento == "Caleta Quichiuto", ]
    fv <- function(ind) { v <- fi$Valor[fi$Indicador == ind]; if (length(v)) v[1] else NA_character_ }
    d <- data.frame(
      Fuente = c("Proyecto (parámetro)", "Levantamiento de sitios (esta base)", "Levantamiento de sitios (esta base)", "Levantamiento de sitios (esta base)",
                 "CNC 2026 (shape nacional)", "CNC 2026 (shape nacional)", "Ficha de diagnóstico", "Ficha de diagnóstico", "Ficha de diagnóstico"),
      Dato = c("Cabida del proyecto (solo familias de la caleta)", "Sitios", "Hogares con registro", "Hogares con ocupantes declarados", "Hogares en catastro", "Hogares en censo",
               "N° de hogares (diagnóstico)", "N° de viviendas en el campamento", "Socios del comité de vivienda"),
      Cifra = c(cabida_q(), nrow(q), nrow(h), sum(!is.na(h$Integrantes_Hogar)), cq$Hogares_Catastro, cq$Hogares_Censo,
                fv("N° de hogares (diagnóstico)"), fv("N° de viviendas en el campamento"), fv("N° socios")), stringsAsFactors = FALSE)
    tabla_dt(d, paginas = 10)
  })
  output$q_ficha_aviso <- renderUI({
    fi <- rv$db$ficha; if (!nrow(fi)) return(p(class = "nota", "No hay ficha cargada en la hoja Ficha_Quichiuto."))
    sosp <- grepl("San Pedro|Villa Venus|MASISA|Fundaci.n Techo", fi$Valor)
    if (any(sosp)) div(class = "alerta-ficha", paste0("⚠ La ficha menciona ", sum(sosp), " texto(s) de San Pedro de la Paz (Villa Venus, MASISA, Techo…). ",
      "Parece traer contenido de otro campamento: valida la ficha antes de usar sus cifras."))
  })
  observe(updateSelectizeInput(session, "q_ficha_sec", choices = unique(rv$db$ficha$Seccion)))
  output$q_ficha <- renderDT({
    fi <- rv$db$ficha; if (length(input$q_ficha_sec)) fi <- fi[fi$Seccion %in% input$q_ficha_sec, ]
    tabla_dt(fi, paginas = 15)
  })

  # ============================================================ PERSONAS
  observeEvent(input$p_limpiar, {
    updateTextInput(session, "p_txt", value = ""); updateSelectInput(session, "p_preset", selected = "")
    for (id in c("p_proy", "p_camp", "p_destino", "p_cond")) updateSelectizeInput(session, id, selected = character(0))
    for (id in c("p_va", "p_origen", "p_catast", "p_vive", "p_subs", "p_aplic", "p_tel", "p_alert", "p_asist", "p_runest", "p_hogar"))
      updateSelectInput(session, id, selected = "")
  })
  p_txt_d <- debounce(reactive(input$p_txt), 350)
  filtro_yn <- function(f, col, val) {
    if (!nzchar(val %||% "")) return(f)
    if (val == "NA") f[is.na(f[[col]]), ] else f[f[[col]] %in% val, ]
  }

  fam_f <- reactive({
    f <- fam()
    q <- norm_txt(p_txt_d() %||% "")
    if (nzchar(q)) {
      for (w in strsplit(q, " ")[[1]]) {
        wd <- gsub("[^0-9k]", "", w)            # permite buscar un RUN escrito con puntos y guion
        f <- f[grepl(w, f$.busqueda, fixed = TRUE) | (nchar(wd) >= 4 & grepl(wd, f$.numeros, fixed = TRUE)), ]
      }
    }
    if (length(input$p_proy))    f <- f[f$Proyecto %in% input$p_proy, ]
    if (length(input$p_camp))    f <- f[f$Campamento %in% input$p_camp, ]
    if (length(input$p_destino)) f <- f[f$Destino %in% input$p_destino, ]
    if (length(input$p_cond))    f <- f[f$Condicion %in% input$p_cond, ]
    f <- filtro_yn(f, "Va_Al_Proyecto", input$p_va)
    if (nzchar(input$p_origen %||% "")) f <- f[f$Origen %in% input$p_origen, ]
    f <- filtro_yn(f, "En_Catastro", input$p_catast); f <- filtro_yn(f, "Vive_Actualmente", input$p_vive)
    f <- filtro_yn(f, "Subsidio", input$p_subs); f <- filtro_yn(f, "Aplicado", input$p_aplic)
    if (identical(input$p_tel, "con"))  f <- f[!is.na(f$Tel_Principal), ]
    if (identical(input$p_tel, "sin"))  f <- f[is.na(f$Tel_Principal), ]
    if (identical(input$p_alert, "con")) f <- f[f$Tiene_Alertas, ]
    if (identical(input$p_alert, "sin")) f <- f[!f$Tiene_Alertas, ]
    f <- switch(input$p_asist %||% "", alguna = f[f$N_Asistencias > 0, ], nunca = f[f$N_Asistencias == 0, ],
                ult_si = f[f$Asistio_Ultima, ], ult_no = f[!f$Asistio_Ultima, ], f)
    if (nzchar(input$p_runest %||% "")) f <- f[f$Estado_RUN %in% input$p_runest, ]
    f <- switch(input$p_hogar %||% "", hogar = f[f$Es_Hogar, ], sitio = f[!f$Es_Hogar, ], f)
    f <- switch(input$p_preset %||% "",
      va_sin_asist = f[f$Cupo_Final == "Sí" & f$Origen == "Campamento" & f$N_Asistencias == 0, ],
      hab_sin_def  = f[f$Proyecto == "Zafarrancho" & f$Origen == "Campamento" & f$Habil %in% "Sí" & is.na(f$Va_Al_Proyecto), ],
      revisar      = f[f$Proyecto == "Zafarrancho" & f$Nodo_Final == "Revisar", ],
      hab_no_va    = f[f$Proyecto == "Zafarrancho" & f$Origen == "Campamento" & f$Habil %in% "Sí" & f$Va_Al_Proyecto %in% "No", ],
      excepcion    = f[f$Proyecto == "Zafarrancho" & f$Habil %in% "No" & f$Va_Al_Proyecto %in% "Sí", ],
      no_vive      = f[f$Proyecto == "Zafarrancho" & f$Vive_Actualmente %in% "No", ],
      no_catastro  = f[f$Proyecto == "Zafarrancho" & f$Origen == "Campamento" & f$En_Catastro %in% "No", ],
      renuncio     = f[grepl("renunci", norm_txt(f$Observaciones)), ],
      q_habiles    = f[f$Proyecto == "Quichiuto" & f$Es_Hogar & f$Habil %in% "Sí", ],
      q_nohabiles  = f[f$Proyecto == "Quichiuto" & f$Es_Hogar & f$Habil %in% "No", ],
      run_mal      = f[f$Es_Hogar & f$Origen == "Campamento" & (f$Estado_RUN != "Válido" | grepl("RUN repetido", f$Alertas_Auto %||% "")), ],
      va_sin_tel   = f[f$Cupo_Final == "Sí" & is.na(f$Tel_Principal) & f$Origen == "Campamento", ],
      f)
    f
  })

  p_tabla_df <- reactive({
    f <- fam_f()
    f <- f[order(f$Origen == "Regular", f$Proyecto, f$Campamento_f, suppressWarnings(as.integer(f$Sitio)), norm_txt(f$Nombre)), ]
    data.frame(ID = f$ID_Jefe_Hogar, Nombre = f$Nombre, RUN = f$RUN_fmt, Proyecto = f$Proyecto, Campamento = f$Campamento_f,
               Sitio = f$Sitio, `Condición` = f$Condicion, `¿Va?` = f$Va_Al_Proyecto, Destino = f$Destino,
               `Teléfono` = f$Tel_Principal, Integrantes = f$Integrantes_Hogar, Asistencias = f$N_Asistencias,
               Alertas = ifelse(f$Tiene_Alertas, "⚠", ""), check.names = FALSE, stringsAsFactors = FALSE)
  })
  output$p_titulo <- renderUI(paste0("Personas / familias (", nrow(fam_f()), " de ", nrow(fam()), ")"))
  output$p_tabla <- renderDT({
    df <- p_tabla_df()
    sel <- which(df$ID %in% isolate(rv$sel_ids))
    tabla_dt(df, sel = list(mode = "multiple", target = "row", selected = sel))
  })
  observeEvent(input$p_tabla_rows_selected, ignoreNULL = FALSE, {
    rv$sel_ids <- p_tabla_df()$ID[input$p_tabla_rows_selected]
  })
  output$p_dl <- downloadHandler(filename = function() paste0("Personas_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
    content = function(file) {
      f <- fam_f(); f <- f[, !names(f) %in% c(".busqueda", ".numeros", "RUN_ok", "RUN_norm", "Campamento_f")]
      openxlsx::write.xlsx(f, file) })

  sel_fam <- reactive({
    ids <- rv$sel_ids; if (length(ids) != 1) return(NULL)
    f <- fam(); r <- f[f$ID_Jefe_Hogar == ids, ]; if (nrow(r)) r[1, ] else NULL
  })

  SN <- c("(sin dato)", "Sí", "No")
  # ---- Panel inferior: ficha (1 persona) o edición en lote (varias)
  output$p_panel <- renderUI({
    ids <- rv$sel_ids
    if (!length(ids)) return(card(p(class = "nota", "Selecciona una fila de la tabla para ver y editar la ficha de la persona. Con varias filas puedes aplicar un cambio en lote.")))
    if (length(ids) > 1) {
      return(card(card_header(paste0("Edición en lote (", length(ids), " familias seleccionadas)")),
        layout_columns(col_widths = c(3, 3, 4, 2),
          selectInput("l_campo", "Campo a cambiar", c("¿Va al proyecto?" = "Va_Al_Proyecto", "Hábil" = "Habil", "En catastro" = "En_Catastro",
                                                      "Vive actualmente" = "Vive_Actualmente", "Subsidio" = "Subsidio", "Subsidio aplicado" = "Aplicado",
                                                      "Proyecto" = "Proyecto", "Campamento" = "Campamento", "Agregar texto a Observaciones" = "Observaciones")),
          uiOutput("l_valor"), textInput("l_motivo", "Motivo del cambio", "Edición en lote"),
          div(br(), actionButton("l_aplicar", "Aplicar", class = "btn-warning"))),
        p(class = "nota", "Se registrará cada cambio en el historial.")))
    }
    r <- sel_fam(); if (is.null(r)) return(NULL)
    yn_sel <- function(id, lab, v) selectInput(id, lab, SN, selected = v %||% "(sin dato)")
    card(card_header(tagList(strong(r$Nombre %||% "(sin nombre)"), " · ", r$ID_Jefe_Hogar, " · ", r$Campamento_f, " · ", r$Proyecto,
                             if (!is.na(r$Sitio)) paste0(" · sitio ", r$Sitio))),
      navset_tab(
        nav_panel("Datos y edición",
          layout_columns(col_widths = c(3, 3, 3, 3),
            div(textInput("f_Nombre", "Nombre", r$Nombre %||% ""), textInput("f_RUN", "RUN", r$RUN_ok %||% ""), uiOutput("f_run_check"),
                selectInput("f_Proyecto", "Proyecto", c("Zafarrancho", "Quichiuto", "Sin proyecto"), selected = r$Proyecto),
                selectInput("f_Origen", "Origen", c("Campamento", "Regular"), selected = r$Origen %||% "Campamento")),
            div(selectInput("f_Campamento", "Campamento", c("(ninguno / regular)", camps()), selected = r$Campamento %||% "(ninguno / regular)"),
                textInput("f_Sitio", "Sitio", r$Sitio %||% ""),
                selectInput("f_Tipo_Sitio", "Tipo de sitio", c("(vivienda)", "Vivienda", "Vivienda deshabitada", "Vivienda no habitada", "Vivienda de veraneo",
                                                              "Vivienda sin moradores (titular fallecida)", "Vivienda sin respuesta", "No residencial", "Bodega", "Sede social", "Taller"),
                            selected = r$Tipo_Sitio %||% "(vivienda)"),
                textInput("f_Tel1", "Teléfono 1", r$Telefono_1 %||% ""), textInput("f_Tel2", "Teléfono 2", r$Telefono_2 %||% "")),
            div(strong("Embudo de Zafarrancho"),
                yn_sel("f_En_Catastro", "En catastro", r$En_Catastro), yn_sel("f_Vive", "Vive actualmente", r$Vive_Actualmente),
                yn_sel("f_Habil", "Hábil", r$Habil), yn_sel("f_Subsidio", "Con subsidio", r$Subsidio),
                yn_sel("f_Aplicado", "Subsidio aplicado", r$Aplicado), yn_sel("f_Va", "¿Va al proyecto?", r$Va_Al_Proyecto)),
            div(textInput("f_Motivo_No_Habil", "Motivo no hábil / factibilización", r$Motivo_No_Habil %||% ""),
                numericInput("f_Integ", "Integrantes / ocupantes", suppressWarnings(as.numeric(r$Integrantes_Hogar)), min = 0, max = 30),
                textInput("f_Ocup1", "Ocupación principal", r$Ocupacion_Principal %||% ""),
                textInput("f_Ocup2", "Ocupación secundaria", r$Ocupacion_Secundaria %||% ""),
                textInput("f_Civil", "Estado civil", r$Estado_Civil %||% ""), textInput("f_Nac", "Nacionalidad", r$Nacionalidad %||% ""),
                textInput("f_FechaNac", "Fecha de nacimiento (AAAA-MM-DD)", r$Fecha_Nacimiento %||% ""))),
          uiOutput("f_preview"),
          layout_columns(col_widths = c(6, 6),
            textAreaInput("f_Obs", "Observaciones", r$Observaciones %||% "", rows = 4, width = "100%"),
            textAreaInput("f_Alertas", "Alertas (manuales)", r$Alertas %||% "", rows = 4, width = "100%")),
          layout_columns(col_widths = c(8, 4),
            textInput("f_Motivo", "Motivo del cambio (queda en el historial)", "", placeholder = "ej: confirmó en terreno / dato del levantamiento"),
            div(br(), actionButton("f_guardar", "💾 Guardar cambios", class = "btn-primary"))),
          p(class = "nota", paste0("Origen del dato: ", r$Fuente_Dato %||% "—", " · Estado RUN: ", r$Estado_RUN %||% "—",
                                   if (!is.na(r$Alertas_Auto)) paste0(" · Alertas automáticas: ", r$Alertas_Auto) else ""))),
        nav_panel("Asistencia", DTOutput("f_asist")),
        nav_panel("Observaciones", uiOutput("f_obs")),
        nav_panel("Bitácora y notas",
          DTOutput("f_bit"),
          layout_columns(col_widths = c(9, 3), textAreaInput("f_nota", "Agregar nota de seguimiento", rows = 2, width = "100%"),
                         div(br(), actionButton("f_nota_g", "Agregar nota", class = "btn-outline-primary")))),
        nav_panel("Cambios hechos en la app", DTOutput("f_hist"))
      ))
  })

  output$l_valor <- renderUI({
    switch(input$l_campo %||% "Va_Al_Proyecto",
      Campamento = selectInput("l_val", "Nuevo valor", camps()),
      Proyecto = selectInput("l_val", "Nuevo valor", c("Zafarrancho", "Quichiuto", "Sin proyecto")),
      Observaciones = textInput("l_val", "Texto a agregar"),
      selectInput("l_val", "Nuevo valor", SN))
  })

  output$f_run_check <- renderUI({
    r <- norm_run(input$f_RUN %||% ""); if (is.na(r) || nchar(r) < 2) return(NULL)
    ok <- identical(dv_run(substr(r, 1, nchar(r) - 1)), substr(r, nchar(r), nchar(r)))
    div(class = "nota", style = paste0("color:", if (ok) "#1b9e77" else "#d95f02"),
        if (ok) paste0("✔ RUN válido: ", fmt_run(r)) else "⚠ El dígito verificador no corresponde")
  })

  yn_in <- function(x) if (is.null(x) || x %in% c("(sin dato)", "")) NA_character_ else x
  output$f_preview <- renderUI({
    req(input$f_Proyecto)
    tipo <- if (identical(input$f_Tipo_Sitio, "(vivienda)")) NA_character_ else input$f_Tipo_Sitio
    nodo <- calc_nodo(input$f_Proyecto, input$f_Origen, tipo, yn_in(input$f_En_Catastro), yn_in(input$f_Vive), yn_in(input$f_Habil),
                      yn_in(input$f_Subsidio), yn_in(input$f_Aplicado), yn_in(input$f_Va))
    dest <- calc_destino(nodo, input$f_Proyecto, is.na(tipo) | tipo %in% c("Vivienda", "Vivienda deshabitada"))
    exc <- identical(input$f_Proyecto, "Zafarrancho") && identical(yn_in(input$f_Habil), "No") && identical(yn_in(input$f_Va), "Sí")
    div(class = "alert alert-secondary py-1 mb-2", style = "font-size:.85rem",
        strong("Resultado: "), nodo, " · ", strong("Destino: "), dest,
        " · Cupo: ", if (identical(input$f_Proyecto, "Zafarrancho") && grepl("Va al Proyecto|Ingresa al Proyecto", nodo)) "Sí" else "No",
        if (exc) div(style = "color:#d95f02", "⚠ Excepción: una familia no hábil que va al proyecto (queda marcada en las alertas)."))
  })

  # tablas del panel de ficha
  output$f_asist <- renderDT({
    r <- sel_fam(); req(r)
    a <- rv$db$asistencia[rv$db$asistencia$ID_Jefe_Hogar %in% r$ID_Jefe_Hogar, ]
    a <- left_join(a, rv$db$reuniones[, c("ID_Reunion", "Fecha", "Actividad")], by = "ID_Reunion")
    tabla_dt(data.frame(Reunión = a$ID_Reunion, Fecha = fmt_fecha(a$Fecha), Actividad = a$Actividad, Asistió = a$Asistio, Origen = a$Origen_Dato), paginas = 10)
  })
  output$f_obs <- renderUI({
    r <- sel_fam(); req(r); html_obs_familia(obs_long()[obs_long()$ID_Jefe_Hogar == r$ID_Jefe_Hogar, ])
  })
  output$f_bit <- renderDT({
    r <- sel_fam(); req(r); g <- rv$db$registros[rv$db$registros$ID_Jefe_Hogar %in% r$ID_Jefe_Hogar, ]
    tabla_dt(data.frame(Fecha = fmt_fecha(g$Fecha), Tipo = g$Tipo, Título = g$Titulo, Detalle = g$Detalle, Estado = g$Estado), paginas = 10)
  })
  output$f_hist <- renderDT({
    r <- sel_fam(); req(r); h <- rv$db$historial[rv$db$historial$ID_Jefe_Hogar %in% r$ID_Jefe_Hogar, ]
    tabla_dt(h[order(h$Fecha_Hora, decreasing = TRUE), c("Fecha_Hora", "Usuario", "Campo", "Valor_Anterior", "Valor_Nuevo", "Motivo")], paginas = 10)
  })

  # ---- reglas de cambio (se usan en ficha y en lote)
  cambio_de <- function(r, campo, nuevo, motivo) {
    a <- vacio_a_na(r[[campo]]); n <- vacio_a_na(nuevo)
    if (identical(a, n)) return(NULL)
    data.frame(ID_Jefe_Hogar = r$ID_Jefe_Hogar, Nombre = r$Nombre, Campo = campo, Anterior = a, Nuevo = n, Motivo = motivo, stringsAsFactors = FALSE)
  }
  cambios_campamento <- function(r, valor, motivo) {
    v <- if (identical(valor, "(ninguno / regular)")) NA_character_ else valor
    out <- cambio_de(r, "Campamento", v, motivo)
    if (!is.null(out)) {
      cm <- rv$db$campamentos; com <- cm$Comuna[match(v, cm$Campamento)]
      if (!is.na(com) && !identical(com, r$Comuna)) out <- dplyr::bind_rows(out, cambio_de(r, "Comuna", com, motivo))
    }
    out
  }

  observeEvent(input$f_guardar, {
    r <- sel_fam(); req(r)
    motivo <- if (nzchar(trimws(input$f_Motivo %||% ""))) input$f_Motivo else "Edición manual"
    tipo <- if (identical(input$f_Tipo_Sitio, "(vivienda)")) NA_character_ else input$f_Tipo_Sitio
    val <- list(Nombre = input$f_Nombre, RUN = input$f_RUN, Proyecto = input$f_Proyecto, Origen = input$f_Origen, Sitio = input$f_Sitio,
                Tipo_Sitio = tipo, En_Catastro = yn_in(input$f_En_Catastro), Vive_Actualmente = yn_in(input$f_Vive), Habil = yn_in(input$f_Habil),
                Subsidio = yn_in(input$f_Subsidio), Aplicado = yn_in(input$f_Aplicado), Va_Al_Proyecto = yn_in(input$f_Va),
                Motivo_No_Habil = input$f_Motivo_No_Habil, Telefono_1 = norm_tel(input$f_Tel1), Telefono_2 = norm_tel(input$f_Tel2),
                Integrantes_Hogar = if (is.na(input$f_Integ)) NA else as.character(input$f_Integ),
                Ocupacion_Principal = input$f_Ocup1, Ocupacion_Secundaria = input$f_Ocup2, Estado_Civil = input$f_Civil,
                Nacionalidad = input$f_Nac, Fecha_Nacimiento = input$f_FechaNac, Observaciones = input$f_Obs, Alertas = input$f_Alertas)
    c1 <- lapply(names(val), function(k) cambio_de(r, k, val[[k]], motivo))
    c1[[length(c1) + 1]] <- cambios_campamento(r, input$f_Campamento, motivo)
    cc <- dplyr::bind_rows(c1)
    if (!nrow(cc)) { showNotification("No hay cambios que guardar.", type = "warning"); return() }
    guardar(guardar_cambios_familias(DB_FILE, cc), paste0("Guardados ", nrow(cc), " cambio(s) ✔"))
  })

  observeEvent(input$l_aplicar, {
    ids <- rv$sel_ids; req(length(ids) > 1, input$l_campo)
    f <- fam(); motivo <- if (nzchar(trimws(input$l_motivo %||% ""))) input$l_motivo else "Edición en lote"
    campo <- input$l_campo
    res <- dplyr::bind_rows(lapply(ids, function(id) {
      r <- f[f$ID_Jefe_Hogar == id, ][1, ]
      if (campo == "Observaciones") {
        nuevo <- paste(na.omit(c(r$Observaciones, paste0(format(Sys.Date(), "%d-%m-%Y"), ": ", input$l_val))), collapse = " / ")
        cambio_de(r, "Observaciones", nuevo, motivo)
      } else if (campo == "Campamento") cambios_campamento(r, input$l_val, motivo)
      else cambio_de(r, campo, yn_in(input$l_val) %||% NA_character_, motivo)
    }))
    if (!nrow(res)) { showNotification("No hay cambios que guardar.", type = "warning"); return() }
    guardar(guardar_cambios_familias(DB_FILE, res), paste0("Lote aplicado: ", nrow(res), " cambio(s) en ", length(ids), " familias ✔"))
  })

  observeEvent(input$f_nota_g, {
    r <- sel_fam(); req(r, nzchar(trimws(input$f_nota %||% "")))
    agregar_registro(list(Fecha = format(Sys.Date()), Tipo = "Seguimiento de familia", Campamento = r$Campamento,
                          ID_Jefe_Hogar = r$ID_Jefe_Hogar, Titulo = paste("Nota:", r$Nombre), Detalle = input$f_nota,
                          Responsable = Sys.info()[["user"]], Estado = "Abierto"))
    updateTextAreaInput(session, "f_nota", value = "")
  })

  # ---- Agregar familia nueva
  observeEvent(input$p_nueva, {
    showModal(modalDialog(title = "Agregar familia o sitio a la base", size = "l", easyClose = FALSE,
      layout_columns(col_widths = c(4, 4, 4),
        div(textInput("n_nombre", "Nombre completo"), textInput("n_run", "RUN (con guion)"),
            selectInput("n_proy", "Proyecto", c("Zafarrancho", "Quichiuto", "Sin proyecto")),
            selectInput("n_origen", "Origen", c("Campamento", "Regular"))),
        div(selectInput("n_camp", "Campamento", c("(ninguno / regular)", camps())), textInput("n_sitio", "Sitio"),
            textInput("n_tel", "Teléfono"), numericInput("n_integ", "Integrantes", NA, min = 1, max = 30)),
        div(selectInput("n_catast", "En catastro", SN), selectInput("n_vive", "Vive actualmente", SN), selectInput("n_habil", "Hábil", SN),
            selectInput("n_subs", "Con subsidio", SN), selectInput("n_aplic", "Subsidio aplicado", SN), selectInput("n_va", "¿Va al proyecto?", SN))),
      textAreaInput("n_obs", "Observaciones", rows = 3, width = "100%"),
      footer = tagList(modalButton("Cancelar"), actionButton("n_ok", "Agregar", class = "btn-primary"))))
  })
  observeEvent(input$n_ok, {
    req(nzchar(trimws(input$n_nombre)))
    cm <- rv$db$campamentos; camp <- if (identical(input$n_camp, "(ninguno / regular)")) NA_character_ else input$n_camp
    prefijo <- if (input$n_origen == "Regular") "REG" else if (input$n_proy == "Quichiuto") "QUI" else "CAMP"
    v <- list(ID_Jefe_Hogar = siguiente_id(rv$db$familias, prefijo), Proyecto = input$n_proy, Origen = input$n_origen,
              Nombre = trimws(input$n_nombre), RUN = trimws(input$n_run), Campamento = camp, Comuna = cm$Comuna[match(camp, cm$Campamento)],
              Sitio = trimws(input$n_sitio), En_Catastro = yn_in(input$n_catast), Vive_Actualmente = yn_in(input$n_vive), Habil = yn_in(input$n_habil),
              Subsidio = yn_in(input$n_subs), Aplicado = yn_in(input$n_aplic), Va_Al_Proyecto = yn_in(input$n_va),
              Telefono_1 = norm_tel(input$n_tel), Integrantes_Hogar = if (is.na(input$n_integ)) "" else as.character(input$n_integ),
              Observaciones = input$n_obs, Fuente_Dato = "Ingresado en el visualizador")
    v <- lapply(v, function(x) if (length(x) == 0 || is.na(x)) "" else x)
    removeModal()
    if (guardar(agregar_familia(DB_FILE, v), paste0("Registro ", v$ID_Jefe_Hogar, " agregado ✔"))) rv$sel_ids <- v$ID_Jefe_Hogar
  })
  # ============================================================ OBSERVACIONES
  obs_base <- reactive({
    o <- obs_long(); req(nrow(o) > 0)
    o <- o[o$Fuente %in% input$o_fuente, ]
    fam_ids <- fam()
    if (identical(input$o_va, "va")) o <- o[o$ID_Jefe_Hogar %in% fam_ids$ID_Jefe_Hogar[fam_ids$Cupo_Final == "Sí"], ]
    if (identical(input$o_va, "hab")) o <- o[o$ID_Jefe_Hogar %in% fam_ids$ID_Jefe_Hogar[fam_ids$Habil %in% "Sí"], ]
    if (length(input$o_camp)) o <- o[o$Campamento %in% input$o_camp, ]
    o
  })
  observeEvent(list(input$o_fuente, input$o_camp, input$o_va), {
    o <- tryCatch(obs_base(), error = function(e) NULL)
    ch <- if (is.null(o)) character(0) else sort(unique(o$Categoria))
    updateSelectizeInput(session, "o_cat", choices = ch, selected = intersect(isolate(input$o_cat), ch))
  }, ignoreNULL = FALSE)
  obs_f <- reactive({
    o <- obs_base()
    if (length(input$o_cat)) o <- o[o$Categoria %in% input$o_cat, ]
    if (nzchar(trimws(input$o_txt %||% ""))) o <- o[grepl(norm_txt(input$o_txt), norm_txt(paste(o$Nombre, o$Texto, o$Categoria)), fixed = TRUE), ]
    o
  })
  output$o_titulo <- renderUI(paste0("Observaciones (", nrow(obs_f()), " registros de ", dplyr::n_distinct(obs_f()$ID_Jefe_Hogar), " familias)"))
  o_tabla_df <- reactive({
    o <- obs_f()
    data.frame(ID = o$ID_Jefe_Hogar, Nombre = o$Nombre, Campamento = o$Campamento, Sitio = o$Sitio, Fuente = o$Fuente,
               `Categoría` = o$Categoria, Observación = o$Texto, check.names = FALSE, stringsAsFactors = FALSE)
  })
  output$o_tabla <- renderDT(tabla_dt(o_tabla_df(), sel = "single"))
  output$o_dl <- downloadHandler(filename = function() paste0("Observaciones_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
                                 content = function(file) openxlsx::write.xlsx(o_tabla_df(), file))
  observeEvent(input$o_tabla_rows_selected, ignoreNULL = FALSE, {
    i <- input$o_tabla_rows_selected
    rv$obs_sel <- if (length(i)) o_tabla_df()$ID[i] else NULL
  })
  output$o_detalle <- renderUI({
    id <- rv$obs_sel; if (is.null(id)) return(NULL)
    r <- fam()[fam()$ID_Jefe_Hogar == id, ][1, ]
    card(card_header(tagList(strong(r$Nombre), " · ", r$Campamento_f, " · ", r$Destino)),
         html_obs_familia(obs_long()[obs_long()$ID_Jefe_Hogar == id, ]),
         actionButton("o_ir", "Abrir ficha en 'Personas'", class = "btn-sm btn-outline-primary mt-2"))
  })
  observeEvent(input$o_ir, {
    rv$sel_ids <- rv$obs_sel
    updateTextInput(session, "p_txt", value = ""); updateSelectInput(session, "p_preset", selected = "")
    bslib::nav_select("nav", "Personas")
    DT::selectRows(DT::dataTableProxy("p_tabla"), which(p_tabla_df()$ID %in% rv$obs_sel))
  })

  # ============================================================ REUNIONES
  actualizar_listas_reunion <- function() {
    r <- reun(); ch <- if (nrow(r)) setNames(r$ID_Reunion, paste0(r$ID_Reunion, " · ", fmt_fecha(r$Fecha), " · ", substr(r$Actividad %||% "", 1, 40))) else character(0)
    updateSelectInput(session, "a_reu", choices = c("➕ Nueva reunión" = "NUEVA", ch), selected = isolate(input$a_reu) %||% "NUEVA")
    updateSelectInput(session, "i_reu", choices = c("➕ Nueva reunión" = "NUEVA", ch), selected = isolate(input$i_reu) %||% "NUEVA")
    updateSelectInput(session, "q_reu", choices = ch, selected = isolate(input$q_reu))
  }
  observeEvent(rv$db$reuniones, actualizar_listas_reunion())

  r_resumen <- reactive({
    r <- reun(); a <- rv$db$asistencia
    if (!nrow(r)) return(data.frame())
    r$Asistentes <- vapply(r$ID_Reunion, function(i) sum(a$ID_Reunion == i & a$Asistio %in% "Sí"), numeric(1))
    r$Registrados <- vapply(r$ID_Reunion, function(i) sum(a$ID_Reunion == i), numeric(1))
    r
  })
  output$r_tabla <- renderDT({
    r <- r_resumen()
    tabla_dt(data.frame(ID = r$ID_Reunion, Fecha = fmt_fecha(r$Fecha), Hora = r$Hora, Tipo = r$Tipo, Actividad = r$Actividad,
                        Lugar = r$Lugar, Asistentes = r$Asistentes, `Estado de la lista` = r$Estado_Asistencia, check.names = FALSE),
             sel = "single", paginas = 10)
  })
  output$r_graf <- renderPlotly(barras_asistencia(rv$db$asistencia, rv$db$reuniones))
  r_sel <- reactive({ i <- input$r_tabla_rows_selected; r <- r_resumen(); if (length(i) == 1 && nrow(r)) r[i, ] else NULL })
  output$r_detalle <- renderUI({
    r <- r_sel(); if (is.null(r)) return(p(class = "nota", "Selecciona una reunión para ver su acta y acuerdos."))
    tagList(h6(paste0(r$ID_Reunion, " · ", fmt_fecha(r$Fecha))),
            p(strong("Actividad: "), r$Actividad %||% "—"), p(strong("Lugar: "), r$Lugar %||% "—"),
            p(strong("Acta / resumen: "), r$Acta_Resumen %||% "—"), p(strong("Acuerdos: "), r$Acuerdos %||% "—"))
  })

  modal_reunion <- function(r = NULL) {
    nueva <- is.null(r)
    modalDialog(title = if (nueva) "Nueva reunión" else paste("Editar", r$ID_Reunion), size = "l", easyClose = FALSE,
      layout_columns(col_widths = c(4, 4, 4),
        dateInput("e_fecha", "Fecha", value = if (nueva) Sys.Date() else as.Date(r$Fecha), format = "dd-mm-yyyy", language = "es"),
        textInput("e_hora", "Hora", if (nueva) "" else r$Hora %||% ""), selectInput("e_tipo", "Tipo", TIPOS_REUNION, selected = if (nueva) "Asamblea" else r$Tipo)),
      textAreaInput("e_actividad", "Actividad", if (nueva) "" else r$Actividad %||% "", rows = 2, width = "100%"),
      textInput("e_lugar", "Lugar", if (nueva) "" else r$Lugar %||% ""),
      textAreaInput("e_acta", "Acta / resumen de lo conversado", if (nueva) "" else r$Acta_Resumen %||% "", rows = 5, width = "100%"),
      textAreaInput("e_acuerdos", "Acuerdos y compromisos", if (nueva) "" else r$Acuerdos %||% "", rows = 3, width = "100%"),
      selectInput("e_estado", "Estado de la lista de asistencia", c("Pendiente de cargar", "Parcial", "Completa"),
                  selected = if (nueva) "Pendiente de cargar" else r$Estado_Asistencia),
      footer = tagList(modalButton("Cancelar"), actionButton("e_ok", "Guardar", class = "btn-primary")))
  }
  e_id <- reactiveVal(NULL)
  observeEvent(input$r_nueva, { e_id(NULL); showModal(modal_reunion()) })
  observeEvent(input$r_editar, { r <- r_sel(); if (is.null(r)) { showNotification("Selecciona una reunión.", type = "warning"); return() }
                                 e_id(r$ID_Reunion); showModal(modal_reunion(r)) })
  observeEvent(input$e_ok, {
    tabla <- rv$db$reuniones
    fila <- data.frame(ID_Reunion = e_id() %||% siguiente_id_reunion(tabla), Fecha = format(input$e_fecha), Hora = vacio_a_na(input$e_hora),
                       Lugar = vacio_a_na(input$e_lugar), Tipo = input$e_tipo, Actividad = vacio_a_na(input$e_actividad),
                       Campamentos_Convocados = NA_character_, Estado_Asistencia = input$e_estado,
                       Acta_Resumen = vacio_a_na(input$e_acta), Acuerdos = vacio_a_na(input$e_acuerdos),
                       Creada = format(Sys.time(), "%Y-%m-%d %H:%M"), stringsAsFactors = FALSE)
    if (!is.null(e_id())) { fila$Creada <- tabla$Creada[tabla$ID_Reunion == e_id()]; fila$Campamentos_Convocados <- tabla$Campamentos_Convocados[tabla$ID_Reunion == e_id()]
                            tabla <- tabla[tabla$ID_Reunion != e_id(), ] }
    removeModal()
    guardar(reescribir_hoja_app(DB_FILE, "Reuniones", bind_rows(tabla, fila)), "Reunión guardada ✔")
  })
  observeEvent(input$r_borrar, {
    r <- r_sel(); if (is.null(r)) { showNotification("Selecciona una reunión.", type = "warning"); return() }
    showModal(modalDialog(title = "Eliminar reunión", paste0("Se eliminará ", r$ID_Reunion, " (", fmt_fecha(r$Fecha), ") y sus ", r$Registrados,
                                                              " registros de asistencia. Se hace un respaldo antes. ¿Continuar?"),
                          footer = tagList(modalButton("Cancelar"), actionButton("r_borrar_ok", "Sí, eliminar", class = "btn-danger"))))
  })
  observeEvent(input$r_borrar_ok, {
    r <- r_sel(); req(r); removeModal()
    guardar(reescribir_hojas_app(DB_FILE, list(Reuniones = rv$db$reuniones[rv$db$reuniones$ID_Reunion != r$ID_Reunion, ],
                                               Asistencia = rv$db$asistencia[rv$db$asistencia$ID_Reunion != r$ID_Reunion, ])), "Reunión eliminada")
  })

  # ============================================================ CARGAR ASISTENCIA
  a_parse <- reactiveVal(NULL)
  observeEvent(input$a_file, {
    res <- tryCatch({
      x <- leer_asistencia_excel(input$a_file$datapath)
      x$asistentes <- cruzar_asistentes(x$asistentes, fam()); x
    }, error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 10); NULL })
    a_parse(res)
    if (!is.null(res)) {
      rr <- res$reunion
      if (!is.na(rr$Fecha)) updateDateInput(session, "a_fecha", value = as.Date(rr$Fecha))
      if (!is.na(rr$Hora)) updateTextInput(session, "a_hora", value = rr$Hora)
      if (!is.na(rr$Lugar)) updateTextInput(session, "a_lugar", value = rr$Lugar)
      if (!is.na(rr$Actividad)) updateTextAreaInput(session, "a_actividad", value = rr$Actividad)
      if (!is.na(rr$Tipo) && rr$Tipo %in% TIPOS_REUNION) updateSelectInput(session, "a_tipo", selected = rr$Tipo)
    }
  })
  output$a_resumen <- renderUI({
    x <- a_parse(); if (is.null(x)) return(p(class = "nota", "Aún no se ha subido ningún archivo."))
    a <- x$asistentes
    tagList(
      div(class = "alert alert-info py-2",
          strong(nrow(a)), " filas leídas · ", strong(sum(a$Asistio == "Sí")), " asistieron · ", strong(sum(a$Asistio == "No")), " no firmaron",
          if (!isTRUE(a$tiene_col_asistio[1])) " (el archivo no tiene columna ASISTIÓ: se tomó a todos como asistentes)"),
      div(class = "mb-2", span(class = "chip", style = "background:#1b9e77", paste("Con RUN/Nombre:", sum(a$Coincidencia %in% c("RUN", "Nombre", "RUN (sin/otro DV)")))),
          span(class = "chip", style = "background:#d95f02", paste("Sin coincidencia:", sum(a$Coincidencia == "Sin coincidencia"))),
          span(class = "chip", style = "background:#e6ab02", paste("Repetidos:", sum(a$Coincidencia == "Repetido en el listado")))),
      if (any(a$Coincidencia == "Sin coincidencia")) p(class = "nota", "Las personas sin coincidencia se guardan igual en la asistencia (aparecen como 'No está en la base'). ",
                                                      "Puedes agregarlas a la base desde Personas → ➕ Agregar familia."))
  })
  output$a_prev <- renderDT({
    x <- a_parse(); req(x); a <- x$asistentes
    tabla_dt(data.frame(`N°` = a$N, Nombre = a$Nombre, RUN = a$RUN, `Teléfono` = a$Telefono, Campamento = a$Campamento, `Asistió` = a$Asistio,
                        Coincidencia = a$Coincidencia, `Nombre en base` = a$Nombre_Base, `Camp. en base` = a$Campamento_Base,
                        Observación = a$Observacion, check.names = FALSE), paginas = 25) |>
      formatStyle("Coincidencia", backgroundColor = styleEqual(c("Sin coincidencia", "Repetido en el listado"), c("#f8d7da", "#fff3cd")))
  })
  observeEvent(input$a_copiar, session$sendCustomMessage("copiar", PROMPT_IA))
  output$a_dl_plantilla <- downloadHandler(filename = function() "Plantilla_asistencia.xlsx",
    content = function(file) excel_plantilla(file, armar_listado(fam()[0, ], "apellido", 40), list(Tipo = "Asamblea")))

  observeEvent(input$a_guardar, {
    x <- a_parse(); if (is.null(x)) { showNotification("Primero sube el Excel.", type = "warning"); return() }
    a <- x$asistentes
    existente <- !identical(input$a_reu, "NUEVA") && nrow(rv$db$asistencia[rv$db$asistencia$ID_Reunion == input$a_reu, ]) > 0
    if (existente) showModal(modalDialog(title = "Reemplazar asistencia", paste0("La reunión ", input$a_reu, " ya tiene asistencia cargada. ¿Reemplazarla con este archivo?"),
        footer = tagList(modalButton("Cancelar"), actionButton("a_guardar_ok", "Sí, reemplazar", class = "btn-warning"))))
    else guardar_asistencia_ahora()
  })
  observeEvent(input$a_guardar_ok, { removeModal(); guardar_asistencia_ahora() })

  guardar_asistencia_ahora <- function() {
    x <- a_parse(); req(x); a <- x$asistentes
    tr <- rv$db$reuniones; ta <- rv$db$asistencia
    if (identical(input$a_reu, "NUEVA")) {
      id <- siguiente_id_reunion(tr)
      tr <- bind_rows(tr, data.frame(ID_Reunion = id, Fecha = format(input$a_fecha), Hora = vacio_a_na(input$a_hora), Lugar = vacio_a_na(input$a_lugar),
                                     Tipo = input$a_tipo, Actividad = vacio_a_na(input$a_actividad), Estado_Asistencia = input$a_estado,
                                     Creada = format(Sys.time(), "%Y-%m-%d %H:%M"), stringsAsFactors = FALSE))
    } else { id <- input$a_reu; tr$Estado_Asistencia[tr$ID_Reunion == id] <- input$a_estado }
    if (!isTRUE(input$a_incluir_no)) a <- a[a$Asistio == "Sí", ]
    nuevas <- data.frame(ID_Reunion = id, ID_Jefe_Hogar = a$ID_Jefe_Hogar, RUN = ifelse(is.na(a$RUN_Base), a$RUN, a$RUN_Base),
                         Nombre = ifelse(is.na(a$Nombre_Base), a$Nombre, a$Nombre_Base),
                         Campamento = ifelse(is.na(a$Campamento_Base), a$Campamento, a$Campamento_Base),
                         Telefono = a$Telefono, Asistio = a$Asistio, Origen_Dato = "Excel cargado",
                         Coincidencia = ifelse(a$Coincidencia == "Sin coincidencia", "No está en la base", a$Coincidencia),
                         Observacion = a$Observacion, stringsAsFactors = FALSE)
    ta <- bind_rows(ta[ta$ID_Reunion != id, ], nuevas)
    ok <- guardar(reescribir_hojas_app(DB_FILE, list(Reuniones = tr, Asistencia = ta)), paste0("Asistencia de ", id, " guardada (", sum(nuevas$Asistio == "Sí"), " asistentes) ✔"))
    if (ok && isTRUE(input$a_tel)) {
      f <- fam(); b <- a[a$Asistio == "Sí" & !is.na(a$ID_Jefe_Hogar) & !is.na(a$Telefono), ]
      b <- b[is.na(f$Telefono_1[match(b$ID_Jefe_Hogar, f$ID_Jefe_Hogar)]), ]
      if (nrow(b)) {
        cc <- data.frame(ID_Jefe_Hogar = b$ID_Jefe_Hogar, Nombre = f$Nombre[match(b$ID_Jefe_Hogar, f$ID_Jefe_Hogar)], Campo = "Telefono_1",
                         Anterior = NA_character_, Nuevo = b$Telefono, Motivo = paste("Teléfono de la lista de asistencia", id), stringsAsFactors = FALSE)
        guardar(guardar_cambios_familias(DB_FILE, cc), paste0("Teléfonos completados: ", nrow(cc)))
      }
    }
    if (ok) { a_parse(NULL); updateSelectInput(session, "a_reu", selected = id) }
  }

  # ============================================================ IMPRIMIR LISTADO
  observeEvent(input$i_reu, {
    if (!identical(input$i_reu, "NUEVA")) {
      r <- rv$db$reuniones[rv$db$reuniones$ID_Reunion == input$i_reu, ]; req(nrow(r) == 1)
      updateTextAreaInput(session, "i_actividad", value = r$Actividad %||% ""); updateTextInput(session, "i_lugar", value = r$Lugar %||% "")
      updateTextInput(session, "i_hora", value = r$Hora %||% ""); updateDateInput(session, "i_fecha", value = as.Date(r$Fecha))
      updateSelectInput(session, "i_tipo", selected = r$Tipo)
    }
  })
  imp_universo <- reactive({
    f <- fam(); f <- f[f$Origen == "Campamento", ]
    if (length(input$i_camp)) f <- f[f$Campamento %in% input$i_camp, ]
    switch(input$i_crit %||% "va", va = f[f$Cupo_Final == "Sí", ], hab = f[f$Habil %in% "Sí", ], todas = f,
           nunca = f[f$Cupo_Final == "Sí" & f$N_Asistencias == 0, ])
  })
  imp_listado <- reactive(armar_listado(imp_universo(), input$i_orden %||% "apellido", input$i_extra %||% 0))
  imp_reunion <- reactive(list(Actividad = input$i_actividad, Fecha = format(input$i_fecha), FechaLarga = fecha_larga(input$i_fecha),
                               Lugar = input$i_lugar, Hora = input$i_hora, Tipo = input$i_tipo))
  output$i_resumen <- renderUI({
    u <- imp_universo()
    div(class = "alert alert-info py-2", strong(nrow(u)), " familias convocadas · ", sum(is.na(u$Tel_Principal)), " sin teléfono · ", sum(is.na(u$RUN_norm)), " sin RUN",
        " · ", strong(nrow(imp_listado())), " filas en la hoja (con espacios en blanco)")
  })
  output$i_prev <- renderDT(tabla_dt(setNames(imp_listado(), c("N°", "NOMBRE", "RUT", "TELÉFONO", "CAMPAMENTO")), paginas = 20))
  output$i_dl_html <- downloadHandler(filename = function() paste0("Listado_asistencia_", format(input$i_fecha, "%Y%m%d"), ".html"),
    content = function(file) writeLines(enc2utf8(html_listado(imp_listado(), imp_reunion(), n_convocados = nrow(imp_universo()))), file, useBytes = TRUE))
  output$i_dl_xlsx <- downloadHandler(filename = function() paste0("Listado_asistencia_", format(input$i_fecha, "%Y%m%d"), ".xlsx"),
    content = function(file) excel_listado(file, imp_listado(), imp_reunion()))
  output$i_dl_plant <- downloadHandler(filename = function() paste0("Plantilla_carga_asistencia_", format(input$i_fecha, "%Y%m%d"), ".xlsx"),
    content = function(file) excel_plantilla(file, imp_listado(), imp_reunion()))
  observeEvent(input$i_registrar, {
    tr <- rv$db$reuniones
    dup <- tr$Fecha == format(input$i_fecha) & norm_txt(tr$Actividad %||% "") == norm_txt(input$i_actividad)
    if (any(dup, na.rm = TRUE)) { showNotification(paste("Ya existe esa reunión:", tr$ID_Reunion[which(dup)[1]]), type = "warning"); return() }
    id <- siguiente_id_reunion(tr)
    fila <- data.frame(ID_Reunion = id, Fecha = format(input$i_fecha), Hora = vacio_a_na(input$i_hora), Lugar = vacio_a_na(input$i_lugar),
                       Tipo = input$i_tipo, Actividad = vacio_a_na(input$i_actividad), Campamentos_Convocados = paste(input$i_camp, collapse = ", "),
                       Estado_Asistencia = "Pendiente de cargar", Creada = format(Sys.time(), "%Y-%m-%d %H:%M"), stringsAsFactors = FALSE)
    guardar(reescribir_hoja_app(DB_FILE, "Reuniones", bind_rows(tr, fila)), paste0("Reunión ", id, " registrada (asistencia pendiente de cargar) ✔"))
  })

  # ============================================================ REGISTRO RÁPIDO
  observe({
    f <- fam(); f <- f[f$Origen == "Campamento", ]
    ch <- if (nrow(f)) setNames(f$ID_Jefe_Hogar, paste0(f$Nombre, " · ", ifelse(is.na(f$RUN_fmt), "sin RUN", f$RUN_fmt), " · ", f$Campamento)) else character(0)
    updateSelectizeInput(session, "q_pers", choices = ch, server = TRUE)
    updateSelectizeInput(session, "g_fam", choices = c("", ch), server = TRUE)
  })
  observeEvent(input$q_guardar, {
    req(input$q_reu, length(input$q_pers) > 0)
    f <- fam(); ta <- rv$db$asistencia
    ya <- ta$ID_Jefe_Hogar[ta$ID_Reunion == input$q_reu & ta$Asistio %in% "Sí"]
    ids <- setdiff(input$q_pers, ya)
    ta <- ta[!(ta$ID_Reunion == input$q_reu & ta$ID_Jefe_Hogar %in% ids), ]
    i <- match(ids, f$ID_Jefe_Hogar)
    nuevas <- data.frame(ID_Reunion = input$q_reu, ID_Jefe_Hogar = ids, RUN = f$RUN_fmt[i], Nombre = f$Nombre[i], Campamento = f$Campamento[i],
                         Telefono = f$Tel_Principal[i], Asistio = "Sí", Origen_Dato = "Manual", Coincidencia = "Manual", stringsAsFactors = FALSE)
    guardar(reescribir_hoja_app(DB_FILE, "Asistencia", bind_rows(ta, nuevas)), paste0(nrow(nuevas), " asistentes marcados ✔"))
    updateSelectizeInput(session, "q_pers", selected = character(0))
  })
  output$q_tabla <- renderDT({
    req(input$q_reu); a <- rv$db$asistencia[rv$db$asistencia$ID_Reunion == input$q_reu & rv$db$asistencia$Asistio %in% "Sí", ]
    tabla_dt(data.frame(Nombre = a$Nombre, RUN = a$RUN, Campamento = a$Campamento, Origen = a$Origen_Dato), paginas = 10)
  })

  # ============================================================ ASISTENCIA POR PERSONA
  x_df <- reactive({
    f <- fam(); f <- f[f$Origen == "Campamento", ]
    if (length(input$x_camp)) f <- f[f$Campamento %in% input$x_camp, ]
    if (isTRUE(input$x_solova)) f <- f[f$Cupo_Final == "Sí", ]
    if (isTRUE(input$x_solonunca)) f <- f[f$N_Asistencias == 0, ]
    r <- rv$db$reuniones[order(rv$db$reuniones$Fecha), ]; a <- rv$db$asistencia[rv$db$asistencia$Asistio %in% "Sí", ]
    out <- data.frame(ID = f$ID_Jefe_Hogar, Nombre = f$Nombre, Campamento = f$Campamento, `Teléfono` = f$Tel_Principal, check.names = FALSE, stringsAsFactors = FALSE)
    for (k in seq_len(nrow(r))) out[[paste0(r$ID_Reunion[k], " ", fmt_fecha(r$Fecha[k]))]] <- ifelse(f$ID_Jefe_Hogar %in% a$ID_Jefe_Hogar[a$ID_Reunion == r$ID_Reunion[k]], "✔", "")
    out$Total <- f$N_Asistencias
    out[order(out$Total, out$Nombre), ]
  })
  output$x_tabla <- renderDT(tabla_dt(x_df(), paginas = 25))
  output$x_dl <- downloadHandler(filename = function() paste0("Asistencia_por_persona_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
                                 content = function(file) openxlsx::write.xlsx(x_df(), file))

  # ============================================================ ACTAS Y SITUACIONES
  agregar_registro <- function(v, adjunto = NULL) {
    tr <- rv$db$registros
    n <- suppressWarnings(max(as.integer(sub("^G-", "", tr$ID_Registro)), 0, na.rm = TRUE)) + 1L
    id <- sprintf("G-%04d", n)
    u <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x)[1]
    fila <- data.frame(ID_Registro = id, Fecha = u(v$Fecha), Tipo = u(v$Tipo), Campamento = u(v$Campamento),
                       ID_Jefe_Hogar = u(v$ID_Jefe_Hogar), Titulo = u(v$Titulo), Detalle = u(v$Detalle),
                       Responsable = u(v$Responsable), Estado = u(v$Estado), Adjunto = u(adjunto),
                       Creado = format(Sys.time(), "%Y-%m-%d %H:%M"), Modificado = NA_character_, stringsAsFactors = FALSE)
    guardar(reescribir_hoja_app(DB_FILE, "Registros", bind_rows(tr, fila)), paste0("Registro ", id, " guardado ✔"))
  }
  observeEvent(input$g_guardar, {
    if (!nzchar(trimws(input$g_titulo %||% ""))) { showNotification("Escribe un título.", type = "warning"); return() }
    adj <- NULL
    if (!is.null(input$g_adj)) {
      nom <- gsub("[^A-Za-z0-9._-]", "_", input$g_adj$name)
      adj <- paste0(format(Sys.time(), "%Y%m%d%H%M%S"), "_", nom)
      file.copy(input$g_adj$datapath, file.path(dirname(DB_FILE), "adjuntos_visualizador", adj))
    }
    agregar_registro(list(Fecha = format(input$g_fecha), Tipo = input$g_tipo,
                          Campamento = if (length(input$g_camp)) paste(input$g_camp, collapse = ", ") else NA_character_,
                          ID_Jefe_Hogar = vacio_a_na(input$g_fam), Titulo = input$g_titulo, Detalle = vacio_a_na(input$g_detalle),
                          Responsable = vacio_a_na(input$g_resp), Estado = input$g_estado), adj)
    updateTextInput(session, "g_titulo", value = ""); updateTextAreaInput(session, "g_detalle", value = "")
  })
  g_df <- reactive({
    g <- rv$db$registros
    if (!nrow(g)) return(g)
    if (length(input$gf_tipo)) g <- g[g$Tipo %in% input$gf_tipo, ]
    if (length(input$gf_estado)) g <- g[g$Estado %in% input$gf_estado, ]
    if (length(input$gf_camp)) g <- g[Reduce(`|`, lapply(input$gf_camp, function(c) grepl(c, g$Campamento %||% "", fixed = TRUE))), ]
    if (nzchar(trimws(input$gf_txt %||% ""))) g <- g[grepl(norm_txt(input$gf_txt), norm_txt(paste(g$Titulo, g$Detalle, g$Responsable)), fixed = TRUE), ]
    g[order(g$Fecha, decreasing = TRUE), ]
  })
  output$g_tabla <- renderDT({
    g <- g_df()
    adj <- ifelse(is.na(g$Adjunto), "", paste0("<a href='adjuntos/", utils::URLencode(g$Adjunto), "' target='_blank'>📎 abrir</a>"))
    d <- data.frame(ID = g$ID_Registro, Fecha = fmt_fecha(g$Fecha), Tipo = g$Tipo, Campamento = g$Campamento,
                    Título = htmltools::htmlEscape(g$Titulo), Detalle = htmltools::htmlEscape(g$Detalle), Estado = g$Estado,
                    Responsable = g$Responsable, Adjunto = adj, stringsAsFactors = FALSE)
    DT::datatable(d, rownames = FALSE, selection = "single", escape = FALSE, class = "compact stripe hover",
                  options = list(pageLength = 10, scrollX = TRUE, language = DT_ES))
  })
  g_sel <- reactive({ i <- input$g_tabla_rows_selected; g <- g_df(); if (length(i) == 1) g[i, ] else NULL })
  observeEvent(input$g_editar, {
    g <- g_sel(); if (is.null(g)) { showNotification("Selecciona un registro.", type = "warning"); return() }
    showModal(modalDialog(title = paste("Editar", g$ID_Registro), size = "l",
      textInput("ge_titulo", "Título", g$Titulo), textAreaInput("ge_detalle", "Detalle", g$Detalle %||% "", rows = 6, width = "100%"),
      selectInput("ge_estado", "Estado", ESTADOS_REGISTRO, selected = g$Estado),
      footer = tagList(modalButton("Cancelar"), actionButton("ge_ok", "Guardar", class = "btn-primary"))))
  })
  observeEvent(input$ge_ok, {
    g <- g_sel(); req(g); tr <- rv$db$registros; i <- which(tr$ID_Registro == g$ID_Registro)
    tr$Titulo[i] <- input$ge_titulo; tr$Detalle[i] <- vacio_a_na(input$ge_detalle); tr$Estado[i] <- input$ge_estado
    tr$Modificado[i] <- format(Sys.time(), "%Y-%m-%d %H:%M")
    removeModal(); guardar(reescribir_hoja_app(DB_FILE, "Registros", tr), "Registro actualizado ✔")
  })
  output$g_dl <- downloadHandler(filename = function() paste0("Bitacora_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
                                 content = function(file) openxlsx::write.xlsx(g_df(), file))

  # ============================================================ DATOS Y RESPALDOS
  output$d_info <- renderUI({
    rv$db$mtime
    tagList(p(strong("Archivo: "), basename(DB_FILE)), p(class = "nota", DB_FILE),
            p(strong("Última modificación: "), format(file.mtime(DB_FILE), "%d-%m-%Y %H:%M")),
            p(nrow(rv$db$familias), " registros de familias/sitios · ", nrow(rv$db$campamentos), " campamentos · ", nrow(rv$db$reuniones),
              " reuniones · ", nrow(rv$db$registros), " registros · ", nrow(rv$db$historial), " cambios en el historial"),
            p(class = "nota", "Cada vez que guardas, la app hace antes un respaldo en la carpeta 'respaldos_visualizador'. ",
              "Si el Excel está abierto en Excel, ciérralo antes de guardar."))
  })
  observeEvent(input$d_recargar, { recargar(); showNotification("Datos recargados desde el Excel", type = "message") })
  observeEvent(input$d_respaldo, { hacer_respaldo(DB_FILE); rv$nonce <- rv$nonce + 1; showNotification("Respaldo creado ✔", type = "message") })
  output$d_dl <- downloadHandler(filename = function() basename(DB_FILE), content = function(file) file.copy(DB_FILE, file, overwrite = TRUE))
  observeEvent(input$d_meta_g, {
    guardar({ guardar_parametro(DB_FILE, "Zafarrancho_Meta_Cupos", input$d_meta)
              guardar_parametro(DB_FILE, "Zafarrancho_Pct_Meta_Campamentos", input$d_pct / 100) }, "Metas actualizadas ✔")
  })
  output$d_respaldos <- renderDT({
    rv$nonce; fs <- list.files(dir_respaldos(DB_FILE), full.names = TRUE)
    d <- data.frame(Respaldo = basename(fs), `Tamaño (KB)` = round(file.size(fs) / 1024), Fecha = format(file.mtime(fs), "%d-%m-%Y %H:%M"), check.names = FALSE)
    tabla_dt(d[order(d$Fecha, decreasing = TRUE), ], paginas = 5)
  })
  output$d_calidad <- renderDT({
    f <- fam(); h <- f[f$Es_Hogar, ]; z <- h[h$Proyecto == "Zafarrancho" & h$Origen == "Campamento", ]
    ct <- cartera()
    dupl_sitio <- h[!is.na(h$Sitio) & !is.na(h$Campamento), ]; dupl_sitio <- sum(duplicated(paste(dupl_sitio$Campamento, dupl_sitio$Sitio)))
    q <- data.frame(Control = c("Hogares de campamento sin RUN", "RUN con dígito verificador inválido", "RUN repetido en 2 o más filas",
                                "Zafarrancho: embudo incompleto (nodo «Revisar»)", "Zafarrancho: hábiles sin definir si van",
                                "Zafarrancho: no hábiles que van al proyecto (excepciones)", "Familias con cupo sin teléfono",
                                "Sitio repetido en un mismo campamento", "Campamentos sin gestión definida",
                                "Campamentos de Tomé en la base que no están en la cartera", "Hogares en base distintos al catastro del CNC (campamentos con proyecto)"),
                    Cantidad = c(sum(h$Origen == "Campamento" & h$Estado_RUN == "Sin RUN"), sum(h$Estado_RUN %in% c("DV inválido", "Inválido")),
                                 sum(grepl("RUN repetido", h$Alertas_Auto %||% "")), sum(z$Nodo_Final == "Revisar"),
                                 sum(z$Habil %in% "Sí" & is.na(z$Va_Al_Proyecto)), sum(z$Habil %in% "No" & z$Va_Al_Proyecto %in% "Sí"),
                                 sum(f$Cupo_Final == "Sí" & is.na(f$Tel_Principal)), dupl_sitio, sum(ct$Gestion == "Sin definir"),
                                 length(setdiff(unique(na.omit(f$Campamento[f$Comuna %in% "Tomé"])), ct$Campamento)),
                                 sum(!is.na(ct$Dif_Catastro) & ct$Dif_Catastro != 0 & !is.na(ct$Proyecto))))
    tabla_dt(q, paginas = 12)
  })
  output$d_hist <- renderDT({
    h <- rv$db$historial; h <- h[order(h$Fecha_Hora, decreasing = TRUE), ]
    tabla_dt(h, paginas = 15)
  })
  output$d_hist_dl <- downloadHandler(filename = function() paste0("Historial_cambios_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
                                      content = function(file) openxlsx::write.xlsx(rv$db$historial, file))
}

# ---- helpers usados por la UI/servidor -----------------------------------------
siguiente_id_reunion <- function(tabla) {
  n <- suppressWarnings(as.integer(sub("^R-", "", tabla$ID_Reunion)))
  sprintf("R-%03d", max(n, 0, na.rm = TRUE) + 1L)
}

html_obs_familia <- function(o) {
  if (!nrow(o)) return(p(class = "nota", "Sin observaciones registradas para esta familia."))
  fuentes <- unique(o$Fuente)
  tagList(lapply(fuentes, function(fu) {
    d <- o[o$Fuente == fu, ]
    tagList(div(class = "obs-f mt-2", paste0(fu, " (", nrow(d), ")")),
            lapply(seq_len(nrow(d)), function(i) div(class = "obs-item", strong(d$Categoria[i]), tags$br(), d$Texto[i])))
  }))
}

# Con TOME_PASSWORD, el servidor real solo se arranca DESPUÉS de validar la clave: antes de eso
# el navegador no recibe ningún dato (las salidas ni siquiera existen).
server <- function(input, output, session) {
  if (!nzchar(PASSWORD)) return(server_main(input, output, session))
  fallos <- 0L; entro <- FALSE
  observeEvent(input$login_go, {
    if (entro) return()
    if (fallos >= 5L) { session$sendCustomMessage("login_err", "Demasiados intentos. Recarga la página."); return() }
    ok_u <- !nzchar(LOGIN_USER) || identical(trimws(input$login_user %||% ""), LOGIN_USER)
    if (ok_u && identical(input$login_pw, PASSWORD)) {
      entro <<- TRUE
      session$sendCustomMessage("login_ok", list())
      isolate(server_main(input, output, session))
    } else {
      fallos <<- fallos + 1L; Sys.sleep(1)
      session$sendCustomMessage("login_err", "Clave o usuario incorrectos")
    }
  })
}

if (is.na(DB_FILE)) shinyApp(ui_sin_base, function(input, output, session) {}) else shinyApp(ui, server)
