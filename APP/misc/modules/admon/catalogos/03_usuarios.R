# Catálogo de usuarios CRM ----
AdministrarUsuariosUI <- function(id) {
  ns <- shiny::NS(id)
  racafeForms::racafeForm(
    size = "compact", variant = "plain",
    shiny::tags$div(class = "row",
      shiny::tags$div(class = "col-12 col-xl-8 mb-3",
        shiny::tags$div(class = "font-weight-bold mb-1", "Usuarios CRM"),
        shiny::tags$div(style = "max-height:65vh;overflow:auto;", gt::gt_output(ns("usuarios"))))),
    racafeForms::racafeFormFooter(
      racafeForms::racafeButton("aplicar", "Aplicar cambios", icon = "floppy-disk",
                                variant = "primary", size = "xs", ns = ns), align = "right"
    )
  )
}

AdministrarUsuarios <- function(id, pedidos, usuario, es_admin) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    origen_rv <- shiny::reactiveVal(NULL)
    borrador_rv <- shiny::reactiveVal(NULL)
    edicion_rv <- shiny::reactiveVal(NULL)
    confirmado_rv <- shiny::reactiveVal(NULL)

    base_r <- shiny::reactive({
      shiny::req(isTRUE(es_admin()))
      .admon_usuarios_actualizacion()
      guardados <- .admon_usuarios_leer_guardados()
      list(guardados = guardados, filas = .admon_usuarios_filas(pedidos(), guardados = guardados))
    })
    filas_r <- shiny::reactive({
      shiny::req(isTRUE(es_admin()))
      borrador_rv() %||% base_r()$filas
    })

    .cambiar <- function(datos) {
      if (is.null(borrador_rv())) origen_rv(base_r()$guardados)
      borrador_rv(datos)
    }

    .evento <- function(clave, tipo, color = FALSE) {
      evento <- jsonlite::toJSON(ns("accion"), auto_unbox = TRUE)
      valor <- jsonlite::toJSON(list(usuario = clave, tipo = tipo), auto_unbox = TRUE)
      if (color) valor <- sub("}$", ',"color":this.value}', valor)
      sprintf("Shiny.setInputValue(%s,%s,{priority:'event'});", evento, valor)
    }

    .boton <- function(clave, tipo, titulo, icono) {
      shiny::tagAppendAttributes(
        racafeForms::racafeButton(paste(clave, tipo, sep = "_"), label = NULL, icon = icono,
          variant = "secondary", size = "xxs", title = titulo, ns = ns),
        onclick = .evento(clave, tipo),
        style = paste0("height:19px!important;min-height:19px!important;",
                       "min-width:19px!important;padding:0 3px!important;margin:0 1px!important;"))
    }

    output$usuarios <- gt::render_gt({
      datos <- filas_r()
      fechas <- ifelse(is.na(datos$ultimo_pedido), "—", format(datos$ultimo_pedido, "%d/%m/%Y"))
      tabla <- data.frame(Numero = seq_len(nrow(datos)), Usuario = datos$usuario, Nombre = datos$nombre,
        Correo = datos$correo, Vigente = ifelse(datos$vigente, "Sí", "No"), Pedido = fechas,
        Color = datos$color, Acciones = datos$usuario)
      gt::gt(tabla) |>
        gt::cols_label(Numero = "#", Usuario = "USUARIO", Nombre = "NOMBRE", Correo = "CORREO",
          Vigente = "VIGENTE", Pedido = "ÚLTIMO PEDIDO", Color = "COLOR", Acciones = "") |>
        gt::cols_width(Numero ~ gt::px(28), Acciones ~ gt::px(90)) |>
        gt::cols_align(align = "center", columns = c("Numero", "Color", "Vigente")) |>
        gt::text_transform(locations = gt::cells_body(columns = "Color"), fn = function(x) {
          lapply(seq_along(x), function(i) {
            clave <- datos$usuario[[i]]
            gt::html(as.character(shiny::tags$input(type = "color", value = x[[i]],
              `aria-label` = paste("Color de", clave), onchange = .evento(clave, "color", color = TRUE),
              style = "width:32px;height:22px;padding:0;border:1px solid #adb5bd;")))
          })
        }) |>
        gt::text_transform(locations = gt::cells_body(columns = "Acciones"), fn = function(x) {
          lapply(seq_along(x), function(i) {
            clave <- x[[i]]
            gt::html(as.character(shiny::tags$span(class = "d-inline-flex",
              .boton(clave, "editar", "Editar", "pen"),
              if (i > 1L) .boton(clave, "subir", "Subir", "arrow-up"),
              if (i < length(x)) .boton(clave, "bajar", "Bajar", "arrow-down"))))
          })
        }) |>
        .admon_tabla_estilo()
    })

    shiny::observeEvent(input$accion, {
      datos <- filas_r()
      clave <- .admon_usuario_codigo(input$accion$usuario)
      shiny::req(length(clave) == 1L, clave %in% datos$usuario)
      i <- match(clave, datos$usuario)
      tipo <- input$accion$tipo
      if (identical(tipo, "editar")) {
        edicion_rv(clave)
        shiny::showModal(racafeForms::racafeModalDetail(
          title = paste("Editar usuario", clave), size = "subventana3",
          racafeForms::racafeForm(
            racafeForms::racafeInputText("nombre", "Nombre de la persona", value = datos$nombre[[i]],
                                         required = TRUE, ns = ns),
            racafeForms::racafeInputText("correo", "Correo", value = datos$correo[[i]], required = TRUE, ns = ns),
            shiny::numericInput(ns("posicion"), "Posición en el listado", value = i, min = 1, max = nrow(datos)),
            racafeForms::racafeInputSwitch("vigente", "Vigente", value = datos$vigente[[i]], ns = ns),
            variant = "plain"
          ),
          footer = racafeForms::racafeModalFooter(
            racafeForms::racafeButtonCancel("cancelar", "Cancelar", ns = ns),
            racafeForms::racafeButtonSave("guardar", "Aceptar", ns = ns)
          )
        ))
      } else if (identical(tipo, "color")) {
        color <- input$accion$color
        shiny::req(length(color) == 1L, grepl("^#[[:xdigit:]]{6}$", color))
        datos$color[[i]] <- toupper(color)
        .cambiar(datos)
      } else if (tipo %in% c("subir", "bajar")) {
        destino <- i + if (tipo == "subir") -1L else 1L
        shiny::req(destino %in% seq_len(nrow(datos)))
        .cambiar(.admon_usuarios_ordenar(datos, clave, destino))
      }
    })

    shiny::observeEvent(input$cancelar, {
      edicion_rv(NULL)
      shiny::removeModal()
    })

    shiny::observeEvent(input$guardar, {
      clave <- edicion_rv()
      datos <- filas_r()
      shiny::req(length(clave) == 1L, clave %in% datos$usuario)
      tryCatch({
        i <- match(clave, datos$usuario)
        datos$nombre[[i]] <- input$nombre %||% ""
        datos$correo[[i]] <- input$correo %||% ""
        datos$vigente[[i]] <- isTRUE(input$vigente)
        columnas <- names(.admon_usuarios_vacio())
        datos[columnas] <- .admon_usuarios_validar(datos[columnas])
        if (!identical(as.numeric(input$posicion), as.numeric(i))) {
          datos <- .admon_usuarios_ordenar(datos, clave, input$posicion)
        }
        .cambiar(datos)
        edicion_rv(NULL)
        shiny::removeModal()
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No se pudo guardar", conditionMessage(e), type = "error")
      })
    })

    shiny::observeEvent(input$aplicar, {
      shiny::req(isTRUE(es_admin()), usuario())
      if (is.null(borrador_rv())) {
        racafeForms::racafeNotify(session, "Sin cambios pendientes", type = "info")
        return(invisible(NULL))
      }
      confirmado_rv(borrador_rv())
      racafeShiny::MostrarModalConfirmacion(ns = ns, titulo = "Aplicar cambios de usuarios CRM",
        texto = "Confirme la actualización del catálogo.", id_cancelar = "cancelar_aplicar",
        id_confirmar = "confirmar_aplicar", label_confirmar = "Aplicar cambios", icono_confirmar = "floppy-disk")
    })

    shiny::observeEvent(input$cancelar_aplicar, {
      confirmado_rv(NULL)
      shiny::removeModal()
    })

    shiny::observeEvent(input$confirmar_aplicar, {
      datos <- confirmado_rv()
      shiny::req(isTRUE(es_admin()), usuario(), !is.null(datos), identical(datos, borrador_rv()))
      confirmado_rv(NULL)
      shiny::removeModal()
      tryCatch({
        .admon_usuarios_guardar_cambios(datos, origen_rv())
        borrador_rv(NULL)
        origen_rv(NULL)
        racafeForms::racafeNotify(session, "Usuarios CRM actualizados", type = "success")
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No se pudo guardar", conditionMessage(e), type = "error")
      })
    })
  })
}
