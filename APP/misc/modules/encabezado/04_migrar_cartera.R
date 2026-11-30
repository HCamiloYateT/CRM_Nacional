# Migrar Cartera ----
MigrarCarteraUI <- function(ns, origen, destino) {
  racafeShiny::racafeOverlayLoader("migracion_loader", ns = ns, triggers = "confirm_migracion",
    racafeForms::racafeForm(
      size = "compact", variant = "plain",
      racafeForms::racafeFormRow(
        .crm_select(
          "frm_AsesorOrigen", "Asesor origen", choices = origen,
          required = TRUE, ns = ns
        ),
        .crm_select(
          "frm_AsesorDestino", "Asesor destino", choices = destino,
          required = TRUE, ns = ns
        )
      ),
      shiny::uiOutput(ns("resumen_migracion")),
      racafeForms::racafeFormFooter(
        racafeForms::racafeButton(
          "btn_migrar_asesor", "Migrar cartera", icon = "people-arrows",
          variant = "primary", size = "xxs", ns = ns
        ), align = "right"
      ),
      shiny::uiOutput(ns("aviso_migracion"))
    )
  )
}

# Migrar Cartera Server ----
MigrarCartera <- function(id, usr, es_admin, clientes_raw,
                         on_success = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    pendiente <- shiny::reactiveVal(NULL)
    guardando <- shiny::reactiveVal(FALSE)
    cartera_rv <- shiny::reactiveVal(NULL)

    # Funciones ----
    ultimo_registro <- function(base) {
      base %>%
        dplyr::mutate(FecProceso = as.POSIXct(FecProceso),
                      CLCliNit = as.character(CLCliNit),
                      LinNegCod = as.character(LinNegCod),
                      CodigoAsesor = .admon_asesor_codigo(Asesor, .admon_usuarios_filas())) %>%
        dplyr::filter(!is.na(CLCliNit), nzchar(CLCliNit),
                      LinNegCod %in% c("10000", "20000", "21000"), !is.na(FecProceso)) %>%
        dplyr::group_by(CLCliNit, LinNegCod) %>%
        dplyr::arrange(dplyr::desc(FecProceso), .by_group = TRUE) %>%
        dplyr::slice_head(n = 1L) %>%
        dplyr::ungroup()
    }

    nombre_opcion <- function(valor, opciones, vacio = "Pendiente") {
      if (is.null(valor) || !length(valor) || is.na(valor) || !nzchar(valor)) return(vacio)
      indice <- match(valor, unname(opciones))
      if (is.na(indice)) valor else names(opciones)[[indice]]
    }

    # Reactivos ----
    cartera_vigente <- shiny::reactive({
      shiny::req(cartera_rv())
      ultimo_registro(cartera_rv())
    })

    asesores_origen_r <- shiny::reactive({
      x <- unique(cartera_vigente()$CodigoAsesor)
      x <- x[!is.na(x) & nzchar(x) & x != "SIN DATO"]
      catalogo <- .admon_usuarios_filas()
      etiquetas <- catalogo$nombre[match(x, catalogo$usuario)]
      stats::setNames(x, dplyr::coalesce(etiquetas, x))
    })

    catalogos_r <- ChoicesReactivos()
    asesores_destino_r <- shiny::reactive(catalogos_r()$personas)

    resumen_migracion_r <- shiny::reactive({
      shiny::req(input$frm_AsesorOrigen, nzchar(input$frm_AsesorOrigen))
      cartera_vigente() %>%
        dplyr::filter(CodigoAsesor == input$frm_AsesorOrigen)
    })

    # Outputs ----
    shiny::observeEvent(list(asesores_origen_r(), asesores_destino_r()), {
      origen <- asesores_origen_r()
      destino <- asesores_destino_r()
      .crm_update_select(session, "frm_AsesorOrigen", choices = origen,
                         selected = intersect(input$frm_AsesorOrigen, unname(origen)))
      .crm_update_select(session, "frm_AsesorDestino", choices = destino,
                         selected = intersect(input$frm_AsesorDestino, unname(destino)))
    }, ignoreNULL = FALSE)

    output$resumen_migracion <- shiny::renderUI({
      origen <- input$frm_AsesorOrigen
      destino <- input$frm_AsesorDestino
      if (is.null(origen) || !nzchar(origen)) return(NULL)
      origen_nombre <- nombre_opcion(origen, asesores_origen_r())
      destino_nombre <- nombre_opcion(destino, asesores_destino_r())
      n <- nrow(resumen_migracion_r())
      racafeForms::racafeInfoGrid(
        racafeForms::racafeInfoItem("CUENTAS Y LÍNEAS", format(
          n, big.mark = SEP_MILES, decimal.mark = SEP_DECIMAL
        )),
        racafeForms::racafeInfoItem("ASESOR ORIGEN", origen_nombre),
        racafeForms::racafeInfoItem("ASESOR DESTINO", destino_nombre),
        columns = 2
      )
    })

    output$aviso_migracion <- shiny::renderUI({
      if (isTRUE(es_admin())) return(NULL)
      racafeForms::racafeFormMessage(
        "Solo puede ser guardado por el administrador.", type = "muted"
      )
    })

    shiny::observe({
      racafeForms::racafeUpdateEnabled(
        session, "btn_migrar_asesor", enabled = isTRUE(es_admin())
      )
    })

    shiny::observeEvent(list(input$frm_AsesorOrigen, input$frm_AsesorDestino), {
      pendiente(NULL)
    }, ignoreInit = TRUE)

    # Migración ----
    shiny::observeEvent(input$btn_migrar_asesor, {
      if (!isTRUE(es_admin())) {
        racafeForms::racafeNotify(session, "Acceso restringido",
          "Solo el administrador puede migrar cartera.", type = "error")
        return(invisible(NULL))
      }
      origen <- input$frm_AsesorOrigen
      destino <- input$frm_AsesorDestino
      if (is.null(origen) || !nzchar(origen) ||
          is.null(destino) || !nzchar(destino)) {
        racafeForms::racafeShowValidation(session, racafeForms::racafeValidateForm(
          input, list(
            frm_AsesorOrigen = list(label = "Asesor origen", required = TRUE, kind = "select"),
            frm_AsesorDestino = list(label = "Asesor destino", required = TRUE, kind = "select")
          ), ns = session$ns
        ), mode = "both")
        return(invisible(NULL))
      }
      if (identical(origen, destino)) {
        racafeForms::racafeNotify(session, "Selección inválida",
          "Origen y destino deben ser diferentes.", type = "warning")
        return(invisible(NULL))
      }
      if (!origen %in% unname(asesores_origen_r())) {
        racafeForms::racafeNotify(session, "Selección inválida",
          "El asesor origen no existe en CRMNALCLIENTE.", type = "warning")
        return(invisible(NULL))
      }
      if (!destino %in% unname(asesores_destino_r())) {
        racafeForms::racafeNotify(session, "Selección inválida",
          "Seleccione un asesor destino activo en el catálogo.", type = "warning")
        return(invisible(NULL))
      }
      base <- shiny::isolate(resumen_migracion_r())
      if (!nrow(base)) {
        racafeForms::racafeNotify(session, "Sin cartera",
          "El asesor origen no tiene cuentas vigentes.", type = "warning")
        return(invisible(NULL))
      }
      pendiente(list(origen = origen, destino = destino, base = base))
      racafeForms::racafeConfirm(
        session = session, id = "confirm_migracion", ns = ns,
        title = "Confirmar migración de cartera",
        text = paste0(
          "Se transferirán ", nrow(base), " cuentas y líneas de negocio de ",
          origen, " a ", destino, ". El nuevo asesor asumirá su seguimiento. ",
          "El cambio puede afectar presupuestos, indicadores y reportes ",
          "comerciales. Se conservarán las cuentas principales y los demás datos."
        ),
        type = "warning", confirm_label = "Confirmar migración"
      )
    })

    shiny::observeEvent(input$confirm_migracion, {
      propuesta <- shiny::isolate(pendiente())
      pendiente(NULL)
      if (!isTRUE(input$confirm_migracion) || is.null(propuesta) ||
          isTRUE(shiny::isolate(guardando()))) return(invisible(NULL))
      if (!isTRUE(es_admin())) return(invisible(NULL))

      guardando(TRUE)
      on.exit(guardando(FALSE), add = TRUE)
      racafeShiny::racafeUpdateOverlayLoader(session, "migracion_loader", TRUE)
      on.exit(racafeShiny::racafeUpdateOverlayLoader(session, "migracion_loader", FALSE), add = TRUE)

      tryCatch({
        asesor_destino <- .admon_asesor_nombre_crm(propuesta$destino)
        vigente <- racafeBD::CargarDatos("CRMNALCLIENTE")
        actual <- ultimo_registro(vigente)
        base <- actual %>%
          dplyr::filter(CodigoAsesor == propuesta$origen)
        claves <- c("CLCliNit", "LinNegCod")
        claves_antes <- propuesta$base %>%
          dplyr::select(dplyr::all_of(claves)) %>% dplyr::distinct()
        claves_ahora <- base %>%
          dplyr::select(dplyr::all_of(claves)) %>% dplyr::distinct()
        cambios <- nrow(dplyr::anti_join(claves_antes, claves_ahora,
                                         by = claves)) +
          nrow(dplyr::anti_join(claves_ahora, claves_antes, by = claves))
        if (cambios > 0L) {
          cartera_rv(vigente)
          clientes_raw(vigente)
          racafeForms::racafeNotify(session, "Cartera modificada",
            "La cartera cambió desde la confirmación. Revise y confirme otra vez.",
            type = "warning", duration = 8)
          return(invisible(NULL))
        }

        payload <- base %>%
          dplyr::transmute(
            FecProceso = Sys.time(), Usr = usr(), LinNegCod, CLCliNit,
            CliNitPpal, Segmento, SSPpto, MNFCCPpto,
            Asesor = asesor_destino, NumMesesRecuperar, Excluir
          )
        if (!nrow(payload)) stop("No hay cuentas disponibles para migrar.")
        racafeBD::AgregarDatos(payload, "CRMNALCLIENTE")
        vigente <- racafeBD::CargarDatos("CRMNALCLIENTE")
        cartera_rv(vigente)
        clientes_raw(vigente)
        if (is.function(on_success)) on_success()
        shiny::removeModal()
        racafeForms::racafeNotify(session, "Cartera migrada",
          paste(nrow(payload), "cuentas y líneas de negocio migradas."),
          type = "success")
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No se pudo migrar",
          conditionMessage(e), type = "error", duration = 8)
      })
    })
    function() {
      pendiente(NULL)
      tryCatch({
        cartera_rv(racafeBD::CargarDatos("CRMNALCLIENTE"))
        origen <- asesores_origen_r()
        if (!length(origen)) {
          return(racafeForms::racafeFormMessage("CRMNALCLIENTE no tiene carteras asignadas.", type = "info"))
        }
        MigrarCarteraUI(ns, origen, asesores_destino_r())
      }, error = function(e) {
        racafeForms::racafeFormMessage(paste("No se pudo cargar CRMNALCLIENTE.", conditionMessage(e)),
                                      type = "error")
      })
    }
  })
}
