# Escalas del mismo catálogo persistido; las etapas mantienen sus reglas del embudo ----
.esc_dimensiones <- c(etapa = "Etapas del ciclo de vida", estado = "Estados comerciales",
  rfm = "Segmentos RFM", prioridad = "Prioridad de tareas", auxiliar = "Colores auxiliares")
.esc_opciones <- function() {
  fijo <- list(etapa = ETAPAS_EMBUDO, prioridad = names(.COLORES_PRIORIDAD),
    auxiliar = c("PRESUPUESTO", "EJECUCIÓN", "RITMO REQUERIDO", "SIN CLASIFICAR"),
    estado = c("ACTIVO", "INACTIVO", "NUEVO"),
    rfm = c("LEALES RECIENTES", "LEALES EN RIESGO", "COMPRA ÚNICA OBSERVADA", "INACTIVOS RELATIVOS",
            "EN DESARROLLO"))
  dplyr::bind_rows(lapply(names(.esc_dimensiones), function(tipo) {
    data.frame(catalogo = tipo, padre = "", padre2 = "", opcion = fijo[[tipo]])
  }))
}

EscalasComercialesUI <- function(id) {
  ns <- shiny::NS(id)
  racafeForms::racafeForm(size = "compact", variant = "plain",
    .crm_select("dimension", "Dimensión", choices = stats::setNames(names(.esc_dimensiones), .esc_dimensiones),
                selected = names(.esc_dimensiones)[[1]], ns = ns),
    gt::gt_output(ns("escalas")),
    racafeForms::racafeFormFooter(
      racafeForms::racafeButtonSave("guardar", "Guardar colores", size = "xs", ns = ns), align = "right"))
}
EscalasComerciales <- function(id, es_admin) {
  shiny::moduleServer(id, function(input, output, session) {
    base <- shiny::reactiveVal(NULL)
    borrador <- shiny::reactiveVal(NULL)
    pendiente <- shiny::reactiveVal(NULL)
    shiny::observeEvent(.admon_choices_actualizacion(), {
      shiny::req(isTRUE(es_admin()), identical(base(), borrador()))
      x <- .admon_choices_leer()
      base(x)
      borrador(x)
    }, ignoreNULL = FALSE)
    opciones <- .esc_opciones()
    output$escalas <- gt::render_gt({
      shiny::req(isTRUE(es_admin()), borrador(), input$dimension)
      filas <- which(opciones$catalogo == input$dimension)
      x <- opciones[filas, , drop = FALSE]
      configurado <- .admon_choices_colores(borrador())
      color <- vapply(filas, function(i) {
        f <- opciones[i, ]
        j <- which(configurado$catalogo == f$catalogo & configurado$opcion == f$opcion)
        if (length(j)) configurado$color[[j[1L]]] else unname(.crm_colores(f$catalogo, f$opcion))
      }, character(1))
      gt::gt(data.frame(Opcion = x$opcion, Color = color)) |>
        gt::cols_label(Opcion = "OPCIÓN", Color = "COLOR") |>
        gt::text_transform(locations = gt::cells_body(columns = "Color"), fn = function(valores) {
          lapply(seq_along(valores), function(i) {
            evento <- jsonlite::toJSON(session$ns("color"), auto_unbox = TRUE)
            js <- sprintf("Shiny.setInputValue(%s,{fila:%d,color:this.value},{priority:'event'})", evento, filas[[i]])
            gt::html(as.character(shiny::tags$input(type = "color", value = color[[i]],
              id = session$ns(paste0("color_", filas[[i]])), `aria-label` = paste("Color de", x$opcion[[i]]),
              style = "width:32px;height:22px;padding:0;border:1px solid #adb5bd;", onchange = js)))
          })
        }) |>
        racafeShiny::gt_minimal_style() |>
        gt::tab_options(table.width = gt::pct(100), table.font.size = gt::px(10), data_row.padding = gt::px(1))
    })
    shiny::observeEvent(input$color, {
      shiny::req(isTRUE(es_admin()))
      i <- input$color$fila; color <- input$color$color; x <- opciones
      shiny::req(length(i) == 1L, is.finite(i), i == trunc(i), i >= 1, i <= nrow(x))
      if (length(color) != 1L || !grepl("^#[[:xdigit:]]{6}$", color)) {
        shiny::showNotification("Color hexadecimal inválido.", type = "error"); return()
      }
      f <- x[i, ]; nuevo <- borrador(); colores <- .admon_choices_colores(nuevo)
      pares <- x[x$catalogo == f$catalogo & seq_len(nrow(x)) != i, , drop = FALSE]
      otros <- if (nrow(pares)) vapply(seq_len(nrow(pares)), function(j) {
        t <- pares[j, ]
        k <- which(colores$catalogo == t$catalogo & colores$padre == t$padre &
          colores$padre2 == t$padre2 & colores$opcion == t$opcion)
        if (length(k)) colores$color[k[1]] else unname(.crm_colores(t$catalogo, t$opcion, t$padre, t$padre2))
      }, character(1)) else character()
      if (!.crm_color_distinguible(color, otros)) {
        k <- which(colores$catalogo == f$catalogo & colores$padre == f$padre &
          colores$padre2 == f$padre2 & colores$opcion == f$opcion)
        anterior <- if (length(k)) colores$color[k[1]] else
          unname(.crm_colores(f$catalogo, f$opcion, f$padre, f$padre2))
        shinyjs::runjs(sprintf("var el=document.getElementById(%s);if(el){el.value=%s;}",
          jsonlite::toJSON(session$ns(paste0("color_", i)), auto_unbox = TRUE),
          jsonlite::toJSON(anterior, auto_unbox = TRUE)))
        shiny::showNotification("Seleccione un color más distinguible de los demás valores de esta dimensión.",
          type = "warning")
        return()
      }
      iguales <- colores$catalogo == f$catalogo & colores$padre == f$padre &
        colores$padre2 == f$padre2 & colores$opcion == f$opcion
      attr(nuevo, "colores") <- rbind(colores[!iguales, ], cbind(f, color = toupper(color)))
      borrador(nuevo)
    })
    shiny::observeEvent(input$guardar, {
      shiny::req(isTRUE(es_admin()), !identical(base(), borrador()))
      pendiente(list(base = base(), nuevo = borrador()))
      racafeShiny::MostrarModalConfirmacion(ns = session$ns, titulo = "Confirmar colores comerciales",
        texto = "Los colores se reutilizarán en todos los tableros. Las reglas de transición no cambian.",
        id_cancelar = "cancelar", id_confirmar = "confirmar",
        label_confirmar = "Guardar colores", icono_confirmar = "floppy-disk")
    })
    shiny::observeEvent(input$cancelar, { pendiente(NULL); shiny::removeModal() })
    shiny::observeEvent(input$confirmar, {
      shiny::req(isTRUE(es_admin()), pendiente())
      x <- pendiente(); pendiente(NULL); shiny::removeModal()
      if (!identical(x$nuevo, borrador())) {
        shiny::showNotification("Los colores cambiaron. Revise y confirme de nuevo.", type = "warning"); return()
      }
      tryCatch({
        .admon_choices_guardar_cambios(x$nuevo, x$base)
        base(x$nuevo)
        racafeForms::racafeNotify(session, "Colores actualizados", type = "success")
      }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error"))
    })
  })
}
