# ==============================================================================
#  graficos.R  -  Gráficos (Sankey del embudo de Zafarrancho, barras) con plotly
# ==============================================================================

plot_vacio <- function(msg) {
  plotly::plot_ly(x = numeric(0), y = numeric(0), type = "scatter", mode = "markers") |>
    plotly::layout(xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
                   annotations = list(list(text = msg, x = 0.5, y = 0.5, xref = "paper", yref = "paper", showarrow = FALSE,
                                           font = list(size = 14, color = "#666"))))
}

.col_alpha <- function(hex, alpha = 0.35) {
  m <- grDevices::col2rgb(hex)
  sprintf("rgba(%d,%d,%d,%.2f)", m[1, ], m[2, ], m[3, ], alpha)
}

PAL_CAMPS <- c("#4e79a7", "#f28e2b", "#59a14f", "#b07aa1", "#76b7b2", "#edc948", "#9c755f", "#bab0ac", "#af7aa1", "#86bcb6")

#' Etapa del embudo (segunda columna del Sankey) a partir de Nodo_Final
etapa_embudo <- function(nodo) {
  dplyr::case_when(
    grepl("^Regular", nodo) ~ "Regular",
    grepl("No en Catastro", nodo) ~ "No está en catastro",
    grepl("Ya no vive", nodo) ~ "Ya no vive",
    grepl("No Hábil", nodo) ~ "Vive - no hábil",
    grepl("Sin Subsidio", nodo) ~ "Hábil - sin subsidio",
    grepl("Aplicado - Va", nodo) ~ "Hábil - subsidio aplicado",
    grepl("No Aplicado", nodo) ~ "Hábil - subsidio sin aplicar",
    TRUE ~ "Datos incompletos")
}

ORDEN_ETAPAS <- c("Regular", "No está en catastro", "Ya no vive", "Vive - no hábil", "Hábil - sin subsidio",
                  "Hábil - subsidio sin aplicar", "Hábil - subsidio aplicado", "Datos incompletos")

#' Sankey de Zafarrancho: campamento -> etapa del embudo -> resultado (cupo / no va / por revisar)
sankey_zafarrancho <- function(f, subtitulo = NULL, proyecto_label = "CUPO EN ZAFARRANCHO") {
  f <- f[f$Proyecto == "Zafarrancho" & f$Es_Hogar, , drop = FALSE]
  if (!nrow(f)) return(plot_vacio("Sin datos para los filtros elegidos"))
  f$etapa <- etapa_embudo(f$Nodo_Final)
  f$resultado <- ifelse(f$Cupo_Final == "Sí", proyecto_label, ifelse(f$etapa == "Datos incompletos", "Por revisar", "No va / se queda"))
  f$camp <- f$Campamento_f
  L <- dplyr::bind_rows(
    f |> dplyr::count(src = camp, tgt = etapa, name = "v"),
    f |> dplyr::count(src = etapa, tgt = resultado, name = "v"))
  camps <- sort(unique(f$camp)); etapas <- intersect(ORDEN_ETAPAS, unique(f$etapa))
  res <- intersect(c(proyecto_label, "No va / se queda", "Por revisar"), unique(f$resultado))
  nodos <- c(camps, etapas, res); idx <- function(x) match(x, nodos) - 1L
  ent <- tapply(L$v, L$tgt, sum); sal <- tapply(L$v, L$src, sum)
  tot <- vapply(nodos, function(n) max(ent[n], sal[n], 0, na.rm = TRUE), numeric(1))
  col_camp <- stats::setNames(rep_len(PAL_CAMPS, length(camps)), camps); col_camp[camps == "Regulares (sin campamento)"] <- "#0b6e4f"
  col_et <- c("Regular" = "#0b6e4f", "No está en catastro" = "#9c755f", "Ya no vive" = "#b07aa1", "Vive - no hábil" = "#d95f02",
              "Hábil - sin subsidio" = "#e6ab02", "Hábil - subsidio sin aplicar" = "#76b7b2", "Hábil - subsidio aplicado" = "#1b9e77",
              "Datos incompletos" = "#8d99ae")[etapas]
  col_res <- c("#1b9e77", "#bab0ac", "#8d99ae")[match(res, c(proyecto_label, "No va / se queda", "Por revisar"))]
  colores <- unname(c(col_camp, col_et, col_res))
  col_link <- ifelse(L$src %in% camps, .col_alpha(colores[match(L$src, nodos)], 0.30), .col_alpha(colores[match(L$tgt, nodos)], 0.35))
  p <- plotly::plot_ly(type = "sankey", orientation = "h", valueformat = "d", valuesuffix = " familias",
    node = list(label = paste0(nodos, " (", tot, ")"), color = colores, pad = 16, thickness = 20, line = list(color = "white", width = 0.6)),
    link = list(source = idx(L$src), target = idx(L$tgt), value = L$v, color = col_link))
  plotly::layout(p, font = list(size = 12), margin = list(l = 10, r = 10, t = 30, b = 10),
                 title = list(text = subtitulo %||% "", font = list(size = 13)))
}

barras_destino <- function(f, porcentaje = FALSE) {
  d <- f |> dplyr::count(Campamento_f, Destino, name = "n")
  if (!nrow(d)) return(plot_vacio("Sin datos"))
  ord <- d |> dplyr::group_by(Campamento_f) |> dplyr::summarise(t = sum(n)) |> dplyr::arrange(dplyr::desc(t))
  d$Campamento_f <- factor(d$Campamento_f, levels = ord$Campamento_f)
  if (porcentaje) d <- d |> dplyr::group_by(Campamento_f) |> dplyr::mutate(n = round(100 * n / sum(n), 1)) |> dplyr::ungroup()
  plotly::plot_ly(d, x = ~Campamento_f, y = ~n, color = ~Destino, colors = PAL_DESTINO, type = "bar",
                  hovertemplate = paste0("%{x}<br>%{fullData.name}: %{y}", if (porcentaje) "%" else "", "<extra></extra>")) |>
    plotly::layout(barmode = "stack", xaxis = list(title = ""), yaxis = list(title = if (porcentaje) "% de familias" else "Familias"),
                   legend = list(orientation = "h", y = -0.3), margin = list(b = 110))
}

barras_cartera <- function(cartera) {
  if (!nrow(cartera)) return(plot_vacio("Sin campamentos"))
  d <- cartera |> dplyr::mutate(h = ifelse(is.na(Hogares_Base) | Hogares_Base == 0, Hogares_Catastro, Hogares_Base)) |>
    dplyr::arrange(dplyr::desc(h))
  d$Campamento <- factor(d$Campamento, levels = d$Campamento)
  plotly::plot_ly(d, x = ~Campamento, y = ~h, color = ~Gestion, colors = PAL_GESTION, type = "bar",
                  hovertemplate = "%{x}<br>%{y} hogares<br>%{fullData.name}<extra></extra>") |>
    plotly::layout(barmode = "stack", xaxis = list(title = ""), yaxis = list(title = "Hogares (base; catastro si no hay base)"),
                   legend = list(orientation = "h", y = -0.35), margin = list(b = 120))
}

barras_asistencia <- function(asist, reun) {
  a <- asist[asist$Asistio %in% "Sí", , drop = FALSE]
  if (!nrow(a) || !nrow(reun)) return(plot_vacio("Aún no hay asistencia cargada"))
  a$Campamento <- ifelse(is.na(a$Campamento), "(sin campamento)", a$Campamento)
  d <- a |> dplyr::count(ID_Reunion, Campamento, name = "n")
  d <- dplyr::left_join(d, reun[, c("ID_Reunion", "Fecha")], by = "ID_Reunion")
  d$Reunion <- paste0(d$ID_Reunion, " (", fmt_fecha(d$Fecha), ")")
  plotly::plot_ly(d, x = ~Reunion, y = ~n, color = ~Campamento, type = "bar") |>
    plotly::layout(barmode = "stack", xaxis = list(title = ""), yaxis = list(title = "Asistentes"),
                   legend = list(orientation = "h", y = -0.25), margin = list(b = 90))
}
