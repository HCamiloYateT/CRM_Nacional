# Funciones Acciones
## Generales ----
# Arma "NIT - Razon Social" para titulos de formularios
.titulo_identificacion <- function(nit, razsoc) {
  nit <- if (EsVacio(nit)) "SIN NIT" else format(nit, scientific = FALSE, trim = TRUE)
  paste0(nit, " - ", if (EsVacio(razsoc)) "SIN RAZÓN SOCIAL" else razsoc)
}
# Escapa comillas simples para condiciones SQL
.rc_escapar_sql <- function(x) gsub("'", "''", x)
# Card generico de resumen (borde de color, header y cuerpo)
.rc_card <- function(borde_color, header, cuerpo, extra_header = NULL, bg = "#FFFFFF") {
  tarjeta <- racafeForms::racafeCard(padding = "compact",
    shiny::tags$div(class = "crm-timeline-header", shiny::tags$div(header), extra_header),
    shiny::tags$div(class = "crm-timeline-text", cuerpo))
  shiny::tagAppendAttributes(tarjeta, class = "crm-timeline-item",
    style = paste0("background:", bg, ";border-left:2px solid ", borde_color, ";"))
}
# Badge con icono y color por etapa del embudo
.badge_etapa <- function(etapa) {
  color <- unname(.COLORES_ETAPA[etapa]); if (is.na(color)) color <- "#6c757d"
  texto <- if (etapa %in% c("CONTACTO", "PROSPECTO")) "#343A40" else "#FFFFFF"
  tags$span(
    style = paste0("display:inline-block; padding:2px 10px; border-radius:10px; ",
                   "background:", color, "; color:", texto, "; font-size:12px; font-weight:600;"),
    etapa
  )
}
# Badge con icono y color por canal de recordatorio (sin uso hoy, se deja para reuso futuro)
.badge_canal <- function(canal) {
  est <- .CANAL_ESTILO[[canal]] %||% list(icono = "circle", color = "#6c757d")
  tags$span(class = "badge", style = paste0("background-color:", est$color, ";color:#fff;"),
            icon(est$icono, class = if (est$icono == "whatsapp") "fab" else NULL), " ", canal)
}
# Etapa vigente de UN contacto, reutilizando derivar_etapa_actual() de embudo/00_Funciones.R
obtener_etapa_contacto <- function(cod_contacto, fila = NULL) {
  cond <- sprintf("CodContacto = '%s'", .rc_escapar_sql(cod_contacto))
  if (is.null(fila)) fila <- CargarDatos("CRMNALCONTACTO", condicion = cond)
  if (nrow(fila) == 0) return(NA_character_)
  historial <- CargarDatos("CRMNALHISTORIALETAPA", condicion = cond)
  historial$FechaHora <- lubridate::as_datetime(historial$FechaHora)
  derivar_etapa_actual(contactos = fila, historial = historial)$Etapa[[1]]
}
# Determina codigo y nombre de linea de negocio a partir del segmento principal
determinar_linea_negocio <- function(segmento_principal) {
  if (is.null(segmento_principal) || is.na(segmento_principal)) {
    return(list(cod = NA_character_, nombre = NA_character_))
  }
  if (segmento_principal == "A LA MEDIDA") {
    return(list(cod = "21000", nombre = "A LA MEDIDA"))
  } else if (segmento_principal %in% c("CONVENCIONALES", "COPRODUCTOS")) {
    return(list(cod = "10000", nombre = "CONVENCIONALES"))
  } else if (segmento_principal == "DIFERENCIADOS") {
    return(list(cod = "20000", nombre = "DIFERENCIADOS"))
  } else {
    return(list(cod = NA_character_, nombre = NA_character_))
  }
}
# Registra una transicion de etapa en el historial — fuente de verdad unica
registrar_transicion_etapa <- function(cod_contacto, etapa_anterior, etapa_nueva, usr,
                                       motivo = NA_character_) {
  registro_historial <- data.frame(
    CodContacto = cod_contacto, EtapaAnterior = etapa_anterior, EtapaNueva = etapa_nueva,
    Usuario = usr, FechaHora = Sys.time(), Motivo = motivo, stringsAsFactors = FALSE
  )
  if ("EsReconstruido" %in% names(CargarDatos("CRMNALHISTORIALETAPA", condicion = "1=0"))) {
    registro_historial$EsReconstruido <- FALSE
  }
  .crm_agregar_datos(registro_historial, "CRMNALHISTORIALETAPA")
}
# Muestra notificacion de error al usuario
NotificarError <- function(error, operacion, codigo_contacto = NULL) {
  mensaje_contacto <- if (!is.null(codigo_contacto)) {
    paste0(" (contacto ", codigo_contacto, ")")
  } else {
    ""
  }
  
  racafeForms::racafeNotify(duration = 6, type = "error",
                          title = paste0("Error al ", operacion, mensaje_contacto, ": ", conditionMessage(error)),
                          session = shiny::getDefaultReactiveDomain())
}
# Registra el error en log de consola/servidor
RegistrarError <- function(error, operacion, usuario = NULL, codigo_contacto = NULL) {
  mensaje_log <- paste0(
    "[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "] ",
    "Operacion: ", operacion,
    " | Usuario: ", usuario %||% "DESCONOCIDO",
    " | Contacto: ", codigo_contacto %||% "N/A",
    " | Error: ", conditionMessage(error)
  )
  message(mensaje_log)
  invisible(mensaje_log)
}
# Combina registro en log + notificacion al usuario ante error de una accion
.ManejarErrorAccion <- function(error, operacion, usuario = NULL, codigo_contacto = NULL) {
  RegistrarError(error = error, operacion = operacion, usuario = usuario,
                 codigo_contacto = codigo_contacto)
  NotificarError(
    error = error,
    operacion = operacion,
    codigo_contacto = codigo_contacto
  )
}

## Editar ----
# Columna de icono de accion para tablas reactable
.coldef_accion <- function(etiqueta, icono, color) {
  reactable::colDef(
    name = "", minWidth = 46, html = TRUE, sortable = FALSE,
    cell = function(value) {
      as.character(tags$span(
        title = etiqueta,
        style = paste0("display:inline-flex; align-items:center; justify-content:center;",
                       "width:28px; height:28px; border-radius:6px; cursor:pointer;",
                       "background:", color, "; color:white; font-size:12px;"),
        icon(icono)
      ))
    }
  )
}
# Valida NIT: numerico, sin duplicar contacto activo ni CRMNALMARLOT
.ValidarNit <- function(nit_ingresado, codigo_contacto_actual = NULL) {
  if (is.null(nit_ingresado) || nit_ingresado == "" || is.na(nit_ingresado)) return(NULL)
  nit_ingresado <- trimws(nit_ingresado)
  
  if (!EsEnteroPositivo(nit_ingresado)) {
    return(FormatearTexto("* El NIT debe ser un valor numerico valido",
                          negrita = TRUE, color = COLOR_ERROR, tamano_pct = 0.75))
  }
  
  contactos <- CargarDatos("CRMNALCONTACTO")
  if (!is.null(codigo_contacto_actual)) {
    contactos <- contactos %>% filter(CodContacto != codigo_contacto_actual)
  }
  
  if (nit_ingresado %in% contactos$PerCod) {
    return(FormatearTexto("* El NIT ya existe como contacto activo",
                          negrita = TRUE, color = COLOR_ERROR, tamano_pct = 0.75))
  }
  
  # Columna correcta es PerCod, no CLIENTE (verificado contra FormularioLeads.R)
  if (nit_ingresado %in% CargarDatos("CRMNALMARLOT")$PerCod) {
    return(FormatearTexto("* El NIT ya existe en CRMNALMARLOT",
                          negrita = TRUE, color = COLOR_ERROR, tamano_pct = 0.75))
  }
  
  NULL
}
# Valida Razon Social: coincidencia exacta y nombres similares en NCLIENTE/FACT
.ValidarRazonSocial <- function(razon_social_ingresada, codigo_contacto_actual = NULL) {
  if (is.null(razon_social_ingresada) || nchar(trimws(razon_social_ingresada)) < 1) return(NULL)
  
  razon_social_mayuscula <- str_to_upper(razon_social_ingresada)
  coincidencia_exacta <- .BuscarContactoPorRazonSocial(
    razon_social_ingresada = razon_social_ingresada,
    codigo_contacto_actual = codigo_contacto_actual
  )
  
  nombres_similares <- NULL
  if (nchar(razon_social_mayuscula) >= 3) {
    similares_ncliente <- n_cliente %>%
      filter(grepl(razon_social_mayuscula, str_to_upper(PerRazSoc), fixed = TRUE)) %>%
      pull(PerRazSoc) %>% str_to_upper() %>% unique()
    
    similares_facturacion <- data %>%
      filter(grepl(razon_social_mayuscula, str_to_upper(PerRazSoc), fixed = TRUE)) %>%
      pull(PerRazSoc) %>% str_to_upper() %>% unique()
    
    nombres_similares <- unique(c(similares_ncliente, similares_facturacion))
    if (length(nombres_similares) > 5) nombres_similares <- nombres_similares[1:5]
  }
  
  if (!is.null(coincidencia_exacta)) {
    return(FormatearTexto(
      paste0("* Ya existe un contacto con esta razon social (NIT: ",
             coincidencia_exacta$nit %||% "sin NIT", ")"),
      negrita = TRUE, color = "orange", tamano_pct = 0.75
    ))
  }
  
  if (!is.null(nombres_similares) && length(nombres_similares) > 0) {
    return(tagList(
      FormatearTexto("Nombres similares encontrados:", negrita = TRUE, color = "orange", tamano_pct = 0.75),
      tags$ul(lapply(nombres_similares, function(nombre) tags$li(nombre)))
    ))
  }
  
  NULL
}
# Busca un contacto activo con la misma Razon Social exacta
.BuscarContactoPorRazonSocial <- function(razon_social_ingresada, codigo_contacto_actual = NULL) {
  if (is.null(razon_social_ingresada) || nchar(trimws(razon_social_ingresada)) < 1) return(NULL)
  
  razon_social_mayuscula <- str_to_upper(trimws(razon_social_ingresada))
  contactos <- CargarDatos("CRMNALCONTACTO")
  if (!is.null(codigo_contacto_actual)) {
    contactos <- contactos %>% filter(CodContacto != codigo_contacto_actual)
  }
  
  coincidencia <- contactos %>%
    filter(str_to_upper(PerRazSoc) == razon_social_mayuscula) %>%
    slice(1)
  
  if (nrow(coincidencia) == 0) return(NULL)
  
  list(codigo_contacto = coincidencia$CodContacto, nit = coincidencia$PerCod)
}
# Genera IdPersona con timestamp
.generar_id_persona   <- function() paste0("PC-", format(Sys.time(), "%Y%m%d%H%M%OS3") %>% gsub("\\.", "", .))
# Genera IdRed con timestamp
.generar_id_red       <- function() paste0("RD-", format(Sys.time(), "%Y%m%d%H%M%OS3") %>% gsub("\\.", "", .))
# Genera IdTelefono con timestamp
.generar_id_telefono  <- function() paste0("TL-", format(Sys.time(), "%Y%m%d%H%M%OS3") %>% gsub("\\.", "", .))
# Carga el correo empresarial del directorio de un contacto
cargar_info_empresarial_directorio <- function(cod_contacto) {
  .accion_cargar_contacto("CRMNALDIRECTORIOEMPRESARIAL", cod_contacto)
}
# Guarda (upsert) el correo empresarial del directorio de un contacto
guardar_info_empresarial_directorio <- function(cod_contacto, correo_empresarial, usr) {
  fila <- data.frame(CodContacto = cod_contacto, CorreoGeneral = if (EsVacio(correo_empresarial)) NA_character_ else trimws(correo_empresarial),
                     UsuarioMod = usr, FechaHoraModi = Sys.time(), stringsAsFactors = FALSE)
  .crm_reemplazar_datos(fila, "CRMNALDIRECTORIOEMPRESARIAL", llaves = list(CodContacto = cod_contacto))
}
# Lista los telefonos del directorio de un contacto
listar_telefonos_directorio <- function(cod_contacto) {
  .accion_cargar_contacto("CRMNALDIRECTORIOTELEFONO", cod_contacto)
}
# Registra un telefono en el directorio de un contacto
registrar_telefono_directorio <- function(cod_contacto, telefono, usr) {
  fila <- data.frame(IdTelefono = .generar_id_telefono(), CodContacto = cod_contacto,
                     Telefono = trimws(telefono), UsuarioCrea = usr, FechaHoraCrea = Sys.time(),
                     stringsAsFactors = FALSE)
  .crm_agregar_datos(fila, "CRMNALDIRECTORIOTELEFONO")
}
# Elimina un telefono del directorio
eliminar_telefono_directorio <- function(id_telefono) {
  vacio <- CargarDatos("CRMNALDIRECTORIOTELEFONO", condicion = "1=0")
  .crm_reemplazar_datos(vacio, "CRMNALDIRECTORIOTELEFONO", llaves = list(IdTelefono = id_telefono))
}
# Lista las redes sociales del directorio de un contacto
listar_redes_directorio <- function(cod_contacto) {
  .accion_cargar_contacto("CRMNALDIRECTORIORED", cod_contacto)
}
# Registra una red social en el directorio de un contacto
registrar_red_social_directorio <- function(cod_contacto, tipo_red, usuario_red) {
  fila <- data.frame(IdRed = .generar_id_red(), CodContacto = cod_contacto,
                     TipoRedSocial = tipo_red, UsuarioRed = usuario_red, stringsAsFactors = FALSE)
  .crm_agregar_datos(fila, "CRMNALDIRECTORIORED")
}
# Elimina una red social del directorio
eliminar_red_social_directorio <- function(id_red) {
  vacio <- CargarDatos("CRMNALDIRECTORIORED", condicion = "1=0")
  .crm_reemplazar_datos(vacio, "CRMNALDIRECTORIORED", llaves = list(IdRed = id_red))
}
# Lista las personas de contacto del directorio, con sus redes en HTML
listar_personas_directorio <- function(cod_contacto) {
  personas <- tryCatch({
    CargarDatos("CRMNALDIRECTORIOPERSONA",
      condicion = sprintf("CodContacto = '%s'", .rc_escapar_sql(cod_contacto)))
  }, error = function(e) data.frame(IdPersona = character(), Nombre = character(),
                                    Cargo = character(), Telefono = character(), Correo = character()))
  if (nrow(personas) == 0) return(personas %>% mutate(RedesHTML = character()))
  
  # Reutiliza .linea_red_social (mismo helper que Empresarial) en vez de un
  # formateador propio: evita duplicacion de logica de formato y garantiza
  # que el texto del link sea siempre el usuario, nunca el nombre de la red.
  redes <- tryCatch({
    CargarDatos("CRMNALDIRECTORIOPERSONARED", condicion = paste0("IdPersona IN (",
      paste(sprintf("'%s'", .rc_escapar_sql(personas$IdPersona)), collapse = ","), ")")) %>%
      mutate(RedHTML = mapply(.linea_red_social, TipoRedSocial, UsuarioRed)) %>%
      group_by(IdPersona) %>%
      summarise(RedesHTML = paste(RedHTML, collapse = ""), .groups = "drop")
  }, error = function(e) data.frame(IdPersona = character(), RedesHTML = character()))
  
  personas %>%
    left_join(redes, by = "IdPersona") %>%
    mutate(RedesHTML = ifelse(is.na(RedesHTML), "", RedesHTML))
}
# Registra una persona de contacto en el directorio, retorna su IdPersona
registrar_persona_directorio <- function(cod_contacto, nombre, cargo, telefono, correo, usr) {
  id_persona <- .generar_id_persona()
  fila <- data.frame(
    IdPersona = id_persona, CodContacto = cod_contacto, Nombre = nombre, Cargo = cargo,
    Telefono = trimws(telefono),
    Correo = if (EsVacio(correo)) NA_character_ else trimws(correo), UsuarioCrea = usr, FechaHoraCrea = Sys.time(),
    stringsAsFactors = FALSE
  )
  .crm_agregar_datos(fila, "CRMNALDIRECTORIOPERSONA")
  id_persona
}
# Elimina una persona de contacto y sus redes sociales asociadas
eliminar_persona_directorio <- function(id_persona) {
  vacio_persona <- CargarDatos("CRMNALDIRECTORIOPERSONA", condicion = "1=0")
  .crm_reemplazar_datos(vacio_persona, "CRMNALDIRECTORIOPERSONA", llaves = list(IdPersona = id_persona))
  
  redes <- tryCatch(CargarDatos("CRMNALDIRECTORIOPERSONARED") %>% filter(IdPersona == id_persona),
                    error = function(e) data.frame(IdRed = character()))
  vacio_red <- redes %>% filter(FALSE)
  for (id_red in redes$IdRed) {
    .crm_reemplazar_datos(vacio_red, "CRMNALDIRECTORIOPERSONARED", llaves = list(IdRed = id_red))
  }
}
# Registra una red social asociada a una persona de contacto
registrar_red_social_persona_directorio <- function(id_persona, tipo_red, usuario_red) {
  fila <- data.frame(IdRed = .generar_id_red(), IdPersona = id_persona,
                     TipoRedSocial = tipo_red, UsuarioRed = usuario_red, stringsAsFactors = FALSE)
  .crm_agregar_datos(fila, "CRMNALDIRECTORIOPERSONARED")
}
# Arma el link HTML (icono + href) de una red social
.linea_red_social <- function(tipo, usuario) {
  tipo <- toupper(tipo)
  info <- .ICONOS_RED_SOCIAL[[tipo]] %||% list(clase = "fas fa-link", color = "#6c757d")
  as.character(tags$div(
    style = "margin-bottom:3px; white-space:nowrap;",
    tags$i(class = info$clase, style = paste0("color:", info$color, "; width:16px;")),
    tags$a(href = .href_red_social(tipo, usuario), target = "_blank", rel = "noopener",
           style = "margin-left:5px; font-size:12px;", usuario)
  ))
}
# Construye el href correspondiente segun tipo de red social
.href_red_social <- function(tipo, usuario) {
  usuario <- trimws(usuario)
  if (grepl("^https?://", usuario, ignore.case = TRUE)) return(usuario)
  if (identical(tipo, "WhatsApp")) return(paste0("https://wa.me/", gsub("[^0-9]", "", usuario)))
  if (identical(tipo, "Telegram")) return(paste0("https://t.me/", gsub("^@", "", usuario)))
  paste0("https://", gsub("^@", "", usuario))
}
# Genera IdSucursal con timestamp
.generar_id_sucursal  <- function() paste0("SU-", format(Sys.time(), "%Y%m%d%H%M%OS3") %>% gsub("\\.", "", .))
# Guarda (upsert) la ubicacion principal de un contacto
guardar_ubicacion_contacto <- function(cod_contacto, pais, depto, mpio, direccion, lat, lng, usr,
                                       localidad = NA_character_, barrio = NA_character_) {
  fila <- data.frame(CodContacto = cod_contacto, Pais = pais, Depto = depto, Mpio = mpio,
                     Localidad = localidad, Barrio = barrio, Direccion = direccion,
                     lat = lat, lng = lng, UsuarioMod = usr, FechaHoraModi = Sys.time(),
                     stringsAsFactors = FALSE)
  .crm_reemplazar_datos(fila, "CRMNALUBICACION", llaves = list(CodContacto = cod_contacto))
}
# Carga la ubicacion principal de un contacto
cargar_ubicacion_contacto <- function(cod_contacto) {
  .accion_cargar_contacto("CRMNALUBICACION", cod_contacto)
}
# Lista las sucursales de un contacto
listar_sucursales_contacto <- function(cod_contacto) {
  .accion_cargar_contacto("CRMNALSUCURSALES", cod_contacto)
}
# Registra una sucursal; si es principal, desmarca las demas del contacto
registrar_sucursal_contacto <- function(cod_contacto, nombre, tipo, depto, mpio, direccion, lat, lng, es_principal, usr,
                                        localidad = NA_character_, barrio = NA_character_) {
  if (isTRUE(es_principal)) {
    sucursales <- CargarDatos("CRMNALSUCURSALES") %>%
      filter(CodContacto == cod_contacto, EsPrincipal == 1)
    if (nrow(sucursales) > 0) {
      for (id in sucursales$IdSucursal) {
        fila_desmarcada <- sucursales %>% filter(IdSucursal == id) %>% mutate(EsPrincipal = 0)
        .crm_reemplazar_datos(fila_desmarcada, "CRMNALSUCURSALES", llaves = list(IdSucursal = id))
      }
    }
  }
  fila <- data.frame(IdSucursal = .generar_id_sucursal(), CodContacto = cod_contacto, Nombre = nombre,
                     Tipo = tipo, Depto = depto, Mpio = mpio, Localidad = localidad, Barrio = barrio,
                     Direccion = direccion, lat = lat, lng = lng, EsPrincipal = as.numeric(es_principal),
                     UsuarioCrea = usr, FechaHoraCrea = Sys.time(), stringsAsFactors = FALSE)
  .crm_agregar_datos(fila, "CRMNALSUCURSALES")
}
# Elimina una sucursal
eliminar_sucursal_contacto <- function(id_sucursal) {
  vacio <- CargarDatos("CRMNALSUCURSALES", condicion = "1=0")
  .crm_reemplazar_datos(vacio, "CRMNALSUCURSALES", llaves = list(IdSucursal = id_sucursal))
}
# Autocompleta direccion contra Places API (Google)
google_autocompletar_direccion <- function(texto, pais_iso2 = "CO") {
  if (is.null(texto) || length(texto) != 1 || is.na(texto) ||
      !nzchar(trimws(texto)) || nchar(texto) < 4) {
    return(list(status = "TEXTO_CORTO", sugerencias = NULL))
  }
  
  if (!nzchar(Sys.getenv("GOOGLE_MAPS_KEY", Sys.getenv("GOOGLE_API_KEY")))) {
    return(list(status = "SIN_PROVEEDOR", sugerencias = NULL))
  }
  respuesta <- tryCatch({
    httr2::request("https://places.googleapis.com/v1/places:autocomplete") %>%
      httr2::req_headers(
        `Content-Type` = "application/json",
        `X-Goog-Api-Key` = Sys.getenv("GOOGLE_MAPS_KEY", Sys.getenv("GOOGLE_API_KEY"))
      ) %>%
      httr2::req_body_json(list(
        input = texto,
        includedRegionCodes = list(pais_iso2),
        languageCode = "es"
      )) %>%
      httr2::req_error(is_error = function(resp) FALSE) %>%
      httr2::req_perform()
  }, error = function(e) NULL)
  
  if (is.null(respuesta)) {
    return(list(status = "ERROR_CONEXION", sugerencias = NULL))
  }
  if (httr2::resp_status(respuesta) != 200) {
    cuerpo_error <- tryCatch(httr2::resp_body_json(respuesta), error = function(e) NULL)
    mensaje <- cuerpo_error$error$status %||% paste("HTTP", httr2::resp_status(respuesta))
    return(list(status = mensaje, sugerencias = NULL))
  }
  
  datos <- httr2::resp_body_json(respuesta, simplifyVector = FALSE)
  if (length(datos$suggestions) == 0) {
    return(list(status = "ZERO_RESULTS", sugerencias = NULL))
  }
  
  sugerencias <- do.call(rbind, lapply(datos$suggestions, function(s) {
    data.frame(
      texto = s$placePrediction$text$text,
      place_id = s$placePrediction$placeId,
      stringsAsFactors = FALSE
    )
  }))
  list(status = "OK", sugerencias = sugerencias)
}
# Busca dentro de addressComponents de la respuesta de Google
.extraer_componente <- function(componentes, tipo) {
  if (length(componentes) == 0) {
    return(NA_character_)
  }
  for (comp in componentes) {
    if (tipo %in% unlist(comp$types)) {
      return(comp$longText)
    }
  }
  NA_character_
}
# Detalle de un lugar ya seleccionado (Places API)
google_obtener_detalle_lugar <- function(place_id) {
  if (is.null(place_id) || !nzchar(place_id)) {
    return(list(status = "SIN_PLACE_ID"))
  }
  
  if (!nzchar(Sys.getenv("GOOGLE_MAPS_KEY", Sys.getenv("GOOGLE_API_KEY")))) {
    return(list(status = "SIN_PROVEEDOR"))
  }
  respuesta <- tryCatch({
    httr2::request(paste0("https://places.googleapis.com/v1/places/", place_id)) %>%
      httr2::req_headers(
        `X-Goog-Api-Key` = Sys.getenv("GOOGLE_MAPS_KEY", Sys.getenv("GOOGLE_API_KEY")),
        `X-Goog-FieldMask` = "id,formattedAddress,location,addressComponents"
      ) %>%
      httr2::req_error(is_error = function(resp) FALSE) %>%
      httr2::req_perform()
  }, error = function(e) NULL)
  
  if (is.null(respuesta)) {
    return(list(status = "ERROR_CONEXION"))
  }
  if (httr2::resp_status(respuesta) != 200) {
    cuerpo_error <- tryCatch(httr2::resp_body_json(respuesta), error = function(e) NULL)
    mensaje <- cuerpo_error$error$status %||% paste("HTTP", httr2::resp_status(respuesta))
    return(list(status = mensaje))
  }
  
  datos <- httr2::resp_body_json(respuesta, simplifyVector = FALSE)
  componentes <- datos$addressComponents
  
  list(
    status = "OK",
    direccion_formateada = datos$formattedAddress,
    pais = .extraer_componente(componentes, "country"),
    depto = .extraer_componente(componentes, "administrative_area_level_1"),
    mpio = .extraer_componente(componentes, "locality") %||%
      .extraer_componente(componentes, "administrative_area_level_2"),
    sublocalidad = .extraer_componente(componentes, "sublocality_level_1") %||%
      .extraer_componente(componentes, "sublocality"),
    barrio = .extraer_componente(componentes, "neighborhood"),
    lat = datos$location$latitude,
    lng = datos$location$longitude
  )
}
# Carga la informacion de potencial de un contacto
cargar_potencial_contacto <- function(cod_contacto) {
  .accion_cargar_contacto("CRMNALPOTENCIAL", cod_contacto)
}
# Guarda (upsert) la informacion de potencial de un contacto
guardar_potencial_contacto <- function(cod_contacto, es_tostador, alianza, detalle_alianza,
                                       maquila, detalle_maquila, anios_operacion, tipo_compra,
                                       calidades_preferidas, consumo_esperado, unidad_consumo,
                                       frecuencia_compra, certificaciones_interes, observaciones, usr) {
  fila <- data.frame(
    CodContacto = cod_contacto, EsTostador = es_tostador, AlianzaTostadora = alianza,
    DetalleAlianza = detalle_alianza, Maquila = maquila, DetalleMaquila = detalle_maquila,
    AniosOperacion = anios_operacion, TipoCompra = tipo_compra,
    CalidadesPreferidas = paste(calidades_preferidas, collapse = "|"),
    ConsumoEsperado = consumo_esperado, UnidadConsumo = unidad_consumo,
    FrecuenciaCompra = frecuencia_compra,
    CertificacionesInteres = paste(certificaciones_interes, collapse = "|"),
    Observaciones = observaciones, UsuarioMod = usr, FechaHoraModi = Sys.time(),
    stringsAsFactors = FALSE
  )
  .crm_reemplazar_datos(fila, "CRMNALPOTENCIAL", llaves = list(CodContacto = cod_contacto))
}

## Relacionamiento ----
# Badge con icono y color por tipo de gestion
.badge_tipo_gestion <- function(tipo) {
  est <- .GESTION_ESTILO[[tipo]] %||% list(icono = "circle", color = "#212f3d")
  tags$span(class = "badge", style = paste0("background-color:", est$color, ";color:#fff;"),
            icon(est$icono), " ", tipo)
}
# Limpia observers dinamicos de recordatorios/relacionamientos que ya no estan vigentes
.rc_limpiar_observers <- function(rv_list, ids_vigentes) {
  for (btn_id in names(rv_list)) {
    id_rec <- sub("^REC_[A-Za-z]+_", "", btn_id)
    if (!(id_rec %in% ids_vigentes)) {
      rv_list[[btn_id]]$destroy()
      rv_list[[btn_id]] <- NULL
    }
  }
  rv_list
}
# Genera IdRelacionamiento con timestamp
.generar_id_relacionamiento <- function() {
  paste0("RL-", format(Sys.time(), "%Y%m%d%H%M%OS3") %>% gsub("\\.", "", .))
}
# Genera IdRecordatorio con timestamp
.generar_id_recordatorio <- function() {
  paste0("RC-", format(Sys.time(), "%Y%m%d%H%M%OS3") %>% gsub("\\.", "", .))
}
# Registra un relacionamiento (gestion) de un contacto
registrar_relacionamiento <- function(cod_contacto, tipo, comentario, usr) {
  fila <- data.frame(IdRelacionamiento = .generar_id_relacionamiento(), CodContacto = cod_contacto,
                     TipoGestion = tipo, Comentario = comentario, UsuarioCrea = usr,
                     FechaHoraCrea = Sys.time(), stringsAsFactors = FALSE)
  .crm_agregar_datos(fila, "CRMNALRELACIONAMIENTO")
}
# Lista el historial de relacionamiento de un contacto
listar_relacionamiento <- function(cod_contacto) {
  tryCatch({
    cond <- sprintf("CodContacto = '%s'", .rc_escapar_sql(cod_contacto))
    CargarDatos("CRMNALRELACIONAMIENTO", condicion = cond) %>%
      mutate(FechaHoraCrea = as_datetime(FechaHoraCrea)) %>%
      arrange(desc(FechaHoraCrea))
  }, error = function(e) {
    data.frame(IdRelacionamiento = character(), TipoGestion = character(), Comentario = character(),
               UsuarioCrea = character(), FechaHoraCrea = as.POSIXct(character()))
  })
}
# Registra un recordatorio de seguimiento para un contacto
registrar_recordatorio <- function(cod_contacto, asesor, fecha, canal, mensaje, usr) {
  fila <- data.frame(IdRecordatorio = .generar_id_recordatorio(), CodContacto = cod_contacto, Asesor = asesor,
                     FechaRecordatorio = fecha, Canal = canal, Mensaje = mensaje, Enviado = 0,
                     FechaHoraEnvio = as.POSIXct(NA), UsuarioCrea = usr, FechaHoraCrea = Sys.time(),
                     stringsAsFactors = FALSE)
  .crm_agregar_datos(fila, "CRMNALRECORDATORIO")
}
# Lista los recordatorios de un contacto (pendientes primero)
listar_recordatorio <- function(cod_contacto) {
  tryCatch({
    cond <- sprintf("CodContacto = '%s'", .rc_escapar_sql(cod_contacto))
    CargarDatos("CRMNALRECORDATORIO", condicion = cond) %>%
      mutate(FechaRecordatorio = as_datetime(FechaRecordatorio),
             FechaHoraEnvio    = as_datetime(FechaHoraEnvio)) %>%
      arrange(Enviado, FechaRecordatorio)
  }, error = function(e) {
    data.frame(IdRecordatorio = character(), CodContacto = character(), Asesor = character(),
               FechaRecordatorio = as.POSIXct(character()), Canal = character(), Mensaje = character(),
               Enviado = numeric(), FechaHoraEnvio = as.POSIXct(character()),
               UsuarioCrea = character(), FechaHoraCrea = as.POSIXct(character()),
               stringsAsFactors = FALSE)
  })
}

## Promover ----
# Choices "NIT - Razon Social" del cliente principal, para vincular alianzas
.choices_cliente_ppal <- function() {
  clientes_actual %>%
    distinct(CliNitPpal) %>%
    left_join(n_cliente %>% select(CliNitPpal = PerCod, PerRazSoc), by = "CliNitPpal") %>%
    distinct(CliNitPpal, PerRazSoc) %>%
    filter(!is.na(CliNitPpal), !is.na(PerRazSoc)) %>%
    arrange(PerRazSoc) %>%
    {setNames(as.character(.$CliNitPpal), paste0(.$CliNitPpal, " - ", .$PerRazSoc))}
}
# Mensaje contextual mostrado al usuario segun a donde promueve la etapa actual (sin uso detectado; revisar)
.mensaje_promocion_destino <- function(etapa, destino_contacto = NULL) {
  switch(etapa,
         "CONTACTO"  = if (identical(destino_contacto, "PROSPECTO")) {
           "La promoción llevará este contacto al estado PROSPECTO."
         } else {
           "La promoción llevará este contacto al estado LEAD."
         },
         "PROSPECTO" = "La promoción llevará este prospecto al estado LEAD.",
         "LEAD"      = "Al vincular el NIT de facturación, este lead pasará al estado CLIENTE.",
         NULL
  )}
# Genera IdAlianza con timestamp
.generar_id_alianza <- function() paste0("AL-", format(Sys.time(), "%Y%m%d%H%M%OS3") %>% gsub("\\.", "", .))
# Registra una alianza (Prospecto vinculado a un Cliente existente)
registrar_alianza_prospecto <- function(cod_contacto, cod_cliente_aliado, usr, observacion = NA_character_) {
  fila <- data.frame(
    IdAlianza = .generar_id_alianza(), CodContacto = cod_contacto, CodClienteAliado = cod_cliente_aliado,
    UsuarioCrea = usr, FechaHoraCrea = Sys.time(), Observacion = observacion, stringsAsFactors = FALSE
  )
  .crm_agregar_datos(fila, "CRMNALPROSPECTOALIANZA")
  invisible(fila)
}
# Promueve un Contacto a Prospecto, registrando sus alianzas
convertir_contacto_a_prospecto <- function(cod_contacto, cods_cliente_aliado, usr, observacion = NA_character_) {
  if (!identical(obtener_etapa_contacto(cod_contacto), "CONTACTO")) {
    stop("Solo un Contacto vigente puede promoverse a Prospecto. Actualice la entidad.")
  }
  if (length(cods_cliente_aliado) == 0) stop("Debe vincular al menos una alianza")
  for (cod_cliente in cods_cliente_aliado) registrar_alianza_prospecto(cod_contacto, cod_cliente, usr, observacion)
  registrar_transicion_etapa(cod_contacto, "CONTACTO", "PROSPECTO", usr)
  invisible(NULL)
}
# Inserta la conversion a Lead en CONTACTOLEAD y registra el historial —
# compartida por convertir_contacto_a_lead() y convertir_prospecto_a_lead()
.insertar_conversion_lead <- function(cod_contacto, asesor, segmento, linea_negocio_input,
                                      etapa_anterior, usr) {
  if (!identical(obtener_etapa_contacto(cod_contacto), etapa_anterior)) {
    stop("La etapa cambió o no admite esta promoción a Lead. Actualice la entidad.")
  }
  linea <- determinar_linea_negocio(linea_negocio_input)
  fila_lead <- data.frame(
    CodContacto = cod_contacto, FechaConversion = Sys.time(), CodLinNegocio = linea$cod,
    LinNegocio = linea$nombre, Asesor = asesor, Segmento = segmento, stringsAsFactors = FALSE
  )
  .crm_agregar_datos(fila_lead, "CONTACTOLEAD")
  registrar_transicion_etapa(cod_contacto, etapa_anterior, "LEAD", usr)
  invisible(fila_lead)
}
# Convierte un Contacto en Lead
convertir_contacto_a_lead <- function(cod_contacto, asesor, segmento, linea_negocio_input, usr) {
  .insertar_conversion_lead(cod_contacto, asesor, segmento, linea_negocio_input,
                            etapa_anterior = "CONTACTO", usr = usr)
}
# Reclasifica un Prospecto a Lead — las alianzas existentes NO se eliminan,
# quedan como historial de que ese Lead alguna vez fue Prospecto
convertir_prospecto_a_lead <- function(cod_contacto, asesor, segmento, linea_negocio_input, usr) {
  .insertar_conversion_lead(cod_contacto, asesor, segmento, linea_negocio_input,
                            etapa_anterior = "PROSPECTO", usr = usr)
}
# Registra (upsert) el vinculo manual de NIT de un lead con el NIT que factura
registrar_vinculo_nit <- function(cod_contacto, nit_vinculado, usr, observacion = NA_character_) {
  fila <- data.frame(CodContacto = cod_contacto, NitVinculado = nit_vinculado, UsuarioVinculo = usr,
                     FechaHoraVinculo = Sys.time(), Observacion = observacion, stringsAsFactors = FALSE)
  .crm_reemplazar_datos(fila, "CRMNALVINCULONIT", llaves = list(CodContacto = cod_contacto))
}
# Carga el vinculo de NIT de un contacto, si existe
cargar_vinculo_nit <- function(cod_contacto) {
  tryCatch({
    CargarDatos("CRMNALVINCULONIT") %>% filter(CodContacto == cod_contacto)
  }, error = function(e) data.frame(NitVinculado = character()))
}

## Descartar ----
# Registra (upsert) la razon/motivo de descarte de un contacto
## Descartar ----
registrar_descarte <- function(cod_contacto, etapa, razon1, razon2, razon3, usr) {
  fila <- data.frame(
    CodContacto = cod_contacto, Etapa = etapa, Razon1 = razon1, Razon2 = razon2, Razon3 = razon3,
    UsuarioMod = usr, FechaHoraModi = Sys.time(), stringsAsFactors = FALSE
  )
  .crm_reemplazar_datos(fila, "CRMNALDESCARTE", llaves = list(CodContacto = cod_contacto))
  invisible(fila)
}
.accion_cliente_activo <- function(codigo, fila = NULL, cargar = CargarDatos) {
  if (is.null(fila)) {
    fila <- cargar("CRMNALCONTACTO", condicion = sprintf("CodContacto = '%s'", .rc_escapar_sql(codigo)))
  }
  vinculos <- cargar("CRMNALVINCULONIT")
  nits <- unique(stats::na.omit(c(.crm_id_texto(.gc_columna(fila, "PerCod")),
    .crm_id_texto(.gc_columna(vinculos, "NitVinculado"))[as.character(vinculos$CodContacto) %in% codigo])))
  clientes <- cargar("CRMNALCLIENTE")
  if (all(c("FecProceso", "CLCliNit", "LinNegCod") %in% names(clientes))) {
    clientes <- clientes %>% arrange(desc(FecProceso)) %>% distinct(CLCliNit, LinNegCod, .keep_all = TRUE)
  }
  padres <- .crm_id_texto(.gc_columna(clientes, "CliNitPpal"))
  nits <- unique(c(nits, padres[.crm_id_texto(.gc_columna(clientes, "CLCliNit")) %in% nits]))
  estados <- cargar("CRMNALSEGR")
  if (!all(c("CliNitPpal", "LinNegCod", "FecProceso", "SegmentoRacafe") %in% names(estados))) return(NA)
  estados <- estados[.crm_id_texto(estados$CliNitPpal) %in% nits, , drop = FALSE]
  estados$FecProceso <- as.Date(estados$FecProceso)
  estados <- estados[!is.na(estados$FecProceso) & estados$FecProceso <= Sys.Date(), , drop = FALSE]
  if (!nrow(estados)) return(NA)
  estados <- estados %>% group_by(CliNitPpal, LinNegCod) %>% filter(FecProceso == max(FecProceso)) %>% ungroup()
  estado <- toupper(trimws(as.character(estados$SegmentoRacafe)))
  if (any(estado %in% c("CLIENTE", "ACTIVO") | grepl("NUEVO", estado), na.rm = TRUE)) return(TRUE)
  if (any(is.na(estado) | !grepl("INACTIVO|RECUPERAR", estado))) return(NA)
  FALSE
}
descartar_generico <- function(cod_contacto, etapa_origen, motivo, usr, razon1 = NA_character_,
                               razon2 = NA_character_, razon3 = NA_character_) {
  if (length(motivo) != 1L || is.na(motivo) || !nzchar(trimws(motivo))) stop("Indique el motivo de descarte.")
  if (length(etapa_origen) != 1L || !etapa_origen %in% c("CONTACTO", "PROSPECTO", "LEAD", "CLIENTE") ||
      !identical(obtener_etapa_contacto(cod_contacto), etapa_origen)) {
    stop("La etapa cambió o no permite este descarte. Actualice la entidad.")
  }
  if (identical(etapa_origen, "CLIENTE") && !isFALSE(.accion_cliente_activo(cod_contacto))) {
    stop("No se puede descartar un cliente activo, nuevo o cuyo estado no se haya podido verificar.")
  }
  fila_actual <- CargarDatos("CRMNALCONTACTO") %>% filter(CodContacto == cod_contacto)
  if (nrow(fila_actual) == 0) stop("Contacto no encontrado: ", cod_contacto)

  fila_actual$Estado           <- "DESCARTADO"
  fila_actual$EtapaPreDescarte <- etapa_origen
  fila_actual$UsuarioMod       <- usr
  fila_actual$FechaHoraModi    <- Sys.time()
  
  .crm_reemplazar_datos(fila_actual, "CRMNALCONTACTO", llaves = list(CodContacto = cod_contacto))
  registrar_transicion_etapa(cod_contacto, etapa_origen, "DESCARTADO", usr, motivo = motivo)
  
  # Razon1 separada del motivo completo — si el caller no la provee
  # explicitamente (ej. codigo legacy que aun llama a esta funcion con la
  # firma de 4 argumentos), se extrae la primera razon del catalogo de esa
  # etapa que aparezca como prefijo del texto de motivo; si no matchea
  # ninguna, se guarda "OTRAS" en vez de dejar Razon1 vacio
  if (is.na(razon1)) {
    catalogo <- .RAZONES_DESCARTE[[etapa_origen]] %||% character(0)
    encontrada <- catalogo[vapply(catalogo, function(r) startsWith(motivo %||% "", r), logical(1))]
    razon1 <- if (length(encontrada) > 0) encontrada[[1]] else "OTRAS"
  }
  
  tryCatch({
    registrar_descarte(cod_contacto, etapa_origen, razon1, razon2, razon3, usr)
  }, error = function(e) {
    warning("No se pudo registrar el descarte en CRMNALDESCARTE para ", cod_contacto,
            ": ", conditionMessage(e))
  })
  
  invisible(fila_actual)
}
## Reactivar ----
# Obtiene la etapa previa al descarte de un contacto (fallback CONTACTO)
.obtener_etapa_pre_descarte <- function(cod_contacto) {
  cond <- sprintf("CodContacto = '%s'", .rc_escapar_sql(cod_contacto))
  fila <- tryCatch(CargarDatos("CRMNALCONTACTO", condicion = cond), error = function(e) data.frame())
  if (nrow(fila) == 0 || !"EtapaPreDescarte" %in% names(fila)) return("CONTACTO")
  fila$EtapaPreDescarte[[1]] %||% "CONTACTO"
}
# Reactiva un contacto descartado, devolviendolo a su etapa previa
reactivar_contacto <- function(cod_contacto, usr) {
  fila_actual <- CargarDatos("CRMNALCONTACTO") %>% filter(CodContacto == cod_contacto)
  if (nrow(fila_actual) == 0) stop("Contacto no encontrado: ", cod_contacto)
  
  if (!identical(as.character(fila_actual$Estado[[1]]), "DESCARTADO")) stop("La entidad ya no está descartada.")
  etapa_origen <- if ("EtapaPreDescarte" %in% names(fila_actual)) {
    fila_actual$EtapaPreDescarte[[1]] %||% "CONTACTO"
  } else "CONTACTO"
  
  if (!etapa_origen %in% c("CONTACTO", "PROSPECTO", "LEAD", "CLIENTE")) {
    stop("Revise la etapa previa antes de reactivar esta entidad.")
  }
  fila_actual$Estado        <- "ACTIVO"
  fila_actual$UsuarioMod    <- usr
  fila_actual$FechaHoraModi <- Sys.time()
  
  .crm_reemplazar_datos(fila_actual, "CRMNALCONTACTO", llaves = list(CodContacto = cod_contacto))
  registrar_transicion_etapa(cod_contacto, "DESCARTADO", etapa_origen, usr, motivo = "Reactivación")
  invisible(fila_actual)
}

## CrearOportunidad ----
# Genera IdOportunidad con timestamp
.generar_id_oportunidad <- function() {
  paste0("OP-", format(Sys.time(), "%Y%m%d%H%M%OS3") %>% gsub("\\.", "", .))
}
# Peso del saco (kg) segun linea de negocio, para calculo de toneladas
peso_saco_linneg <- function(linneg) {
  dplyr::case_when(
    linneg == "CONVENCIONALES" ~ 62.5,
    linneg == "A LA MEDIDA"    ~ 70,
    linneg == "DIFERENCIADOS"  ~ 70,
    TRUE                       ~ NA_real_
  )
}
# Registra una nueva oportunidad comercial para un contacto
registrar_oportunidad <- function(cod_contacto, linnegcod, categoria, producto,
                                  fecha_cumplimiento, sacos, margen, comentarios = NA_character_,
                                  etapa, usr, frecuencia = NULL) {
  fila <- data.frame(
    IdOportunidad = .generar_id_oportunidad(),
    CodContacto   = cod_contacto,
    LinNegCod     = linnegcod,
    Categoria     = categoria,
    Producto      = producto,
    FechaCumpOP   = fecha_cumplimiento,
    Sacos         = as.numeric(sacos),
    Margen        = as.numeric(margen),
    Comentarios   = comentarios,
    Etapa         = etapa,
    Descartado    = "NO",
    Razon         = NA_character_,
    UsuarioCrea   = usr,
    FechaHoraCrea = Sys.time(),
    stringsAsFactors = FALSE
  )
  if (!is.null(frecuencia)) {
    if (length(frecuencia) != 1L || !is.finite(frecuencia) || frecuencia <= 0) {
      stop("La frecuencia debe ser un número positivo de días.")
    }
    esquema <- racafeBD::CargarDatos("CRMNALCLOPT", condicion = "1=0")
    if (!"FrecuenciaDias" %in% names(esquema)) {
      stop("Falta FrecuenciaDias en oportunidades. Aplique la migración documentada antes de crear.")
    }
    fila$FrecuenciaDias <- as.numeric(frecuencia)
  }
  .crm_agregar_datos(fila, "CRMNALCLOPT")
  invisible(fila)
}
# Lista las oportunidades de un contacto (sin uso detectado hoy; revisar)
listar_oportunidades <- function(cod_contacto, incluir_descartadas = FALSE) {
  dat <- tryCatch({
    cond <- sprintf("CodContacto = '%s'", .rc_escapar_sql(cod_contacto))
    CargarDatos("CRMNALCLOPT", condicion = cond) %>%
      mutate(FechaHoraCrea = as_datetime(FechaHoraCrea))
  }, error = function(e) {
    data.frame(IdOportunidad = character(), CodContacto = character(), LinNegCod = numeric(),
               Categoria = character(), Producto = character(), FechaCumpOP = as.Date(character()),
               Sacos = numeric(), Margen = numeric(), Comentarios = character(), Etapa = character(),
               Descartado = character(), Razon = character(), UsuarioCrea = character(),
               FechaHoraCrea = as.POSIXct(character()))
  })
  if (!incluir_descartadas) dat <- dat %>% filter(Descartado != "SI")
  dat %>% arrange(desc(FechaHoraCrea))
}

## DescartarOportunidad ----
# Marca una oportunidad como descartada
descartar_oportunidad <- function(id_oportunidad, razon, usr) {
  fila_actual <- CargarDatos("CRMNALCLOPT",
                             condicion = sprintf("IdOportunidad = '%s'", .rc_escapar_sql(id_oportunidad)))
  if (nrow(fila_actual) == 0) stop("La oportunidad no existe o ya fue eliminada")
  if (identical(fila_actual$Descartado[[1]], "SI")) {
    stop("Esta oportunidad ya se encuentra descartada")
  }
  
  fila_actual$Descartado <- "SI"
  fila_actual$Razon <- razon
  .crm_reemplazar_datos(fila_actual, "CRMNALCLOPT", llaves = list(IdOportunidad = id_oportunidad))
  invisible(fila_actual)
}
## Crear Tarea ----
.nota_obtener_etiquetas <- function() {
  notas <- tryCatch(racafeBD::CargarDatos("CRMNALNOTAS"), error = function(e) data.frame())
  
  if (nrow(notas) == 0L || !"Etiquetas" %in% names(notas)) {
    return(character(0))
  }
  
  etiquetas <- notas$Etiquetas
  etiquetas <- etiquetas[!is.na(etiquetas)]
  etiquetas <- etiquetas[nzchar(etiquetas)]
  
  if (length(etiquetas) == 0L) {
    return(character(0))
  }
  
  etiquetas <- unlist(strsplit(etiquetas, "\\|"))
  etiquetas <- trimws(etiquetas)
  etiquetas <- etiquetas[nzchar(etiquetas)]
  
  etiquetas %>%
    stringr::str_to_sentence() %>%
    unique() %>%
    sort()
}
.nota_obtener_consecutivo <- function() {
  notas <- tryCatch(racafeBD::CargarDatos("CRMNALNOTAS"), error = function(e) data.frame())
  
  if (nrow(notas) == 0L || !"cons" %in% names(notas)) {
    return(1L)
  }
  
  consecutivo <- suppressWarnings(max(notas$cons, na.rm = TRUE))
  
  if (!is.finite(consecutivo)) {
    return(1L)
  }
  
  as.integer(consecutivo) + 1L
}
.nota_construir_registro <- function(titulo, tipo, descripcion, fecha_cumplimiento, prioridad, responsable,
                                     etiquetas, actividades, cumplidas, usuario) {
  data.frame(
    cons = .nota_obtener_consecutivo(), titulo = trimws(titulo), Usuario = usuario, Responsable = responsable,
    FechaHoraCrea = Sys.time(), Tipo = tipo, Descripcion = trimws(descripcion %||% ""),
    FechaCumplimiento = fecha_cumplimiento, Actividades = paste(actividades, collapse = "|"),
    Cumplidas = paste(cumplidas, collapse = "|"), Etiquetas = paste(etiquetas, collapse = "|"),
    Prioridad = prioridad, Archivado = 0L, Cumplido = 0L, Respuesta = "", stringsAsFactors = FALSE
  )
}
.nota_actividad_ui <- function(ns, numero) {
  tags$div(id = ns(paste0("NOT_Actividad_", numero)), class = "nota-actividad-row",
           tags$div(class = "nota-actividad-texto",
                    racafeForms::racafeInputText(paste0("NOT_Texto_", numero), label = NULL, value = "",
                                                     placeholder = paste("Actividad", numero), ns = ns)
           ),
           tags$div(class = "nota-actividad-accion",
                    uiOutput(ns(paste0("NOT_BotonCumplir_", numero)))
           ),
           tags$div(class = "nota-actividad-accion",
                    racafeForms::racafeButton(paste0("NOT_Eliminar_", numero), label = NULL, icon = "trash",
                                               variant = "danger", size = "xxs", ns = ns,
                                               title = "Eliminar actividad")
           )
  )
}
## Registrar Competencia----
.registrar_competencia_datos_vacios <- function() {
  data.frame(
    UsuarioCrea = character(),
    FechaHoraCrea = as.POSIXct(character()),
    Competencia = character(),
    PrecioUGQ = numeric(),
    Observaciones = character(),
    stringsAsFactors = FALSE
  )
}
.registrar_competencia_cargar_datos <- function() {
  tryCatch({
    datos <- CargarDatos("CRMNALCOMPETENCIA")
    
    if (is.null(datos)) {
      return(.registrar_competencia_datos_vacios())
    }
    
    datos
  }, error = function(e) {
    .registrar_competencia_datos_vacios()
  })
}
.registrar_competencia_choices <- function(datos) {
  if (is.null(datos) || nrow(datos) == 0L || !"Competencia" %in% names(datos)) {
    return(character(0))
  }
  
  competencias <- as.character(datos$Competencia)
  competencias <- competencias[!is.na(competencias)]
  competencias <- trimws(competencias)
  competencias <- competencias[nzchar(competencias)]
  
  sort(unique(competencias))
}
.registrar_competencia_ugq_actual <- function() {
  indicadores <- .ObtenerIndicadoresActuales(
    uid = uid,
    pwd = pwd
  )
  
  if (is.null(indicadores) || nrow(indicadores) == 0L) {
    return(NA_real_)
  }
  
  valor <- indicadores %>%
    dplyr::filter(as.character(Item) == "Costo UGQ Racafé") %>%
    dplyr::pull(Valor)
  
  if (length(valor) == 0L) {
    return(NA_real_)
  }
  
  suppressWarnings(
    as.numeric(valor[[1]])
  )
}

# Confirmación corporativa de acciones, con los mismos IDs de los formularios ----
.accion_modal_confirmacion <- function(ns, titulo, texto, id_cancelar, id_confirmar, label_confirmar,
                                       icono_confirmar, color_confirmar = NULL, label_cancelar = "Cancelar",
                                       icono_cancelar = "xmark", easyClose = FALSE, clase = "aviso") {
  # SweetAlert conserva el formulario abierto y sus bindings debajo de la confirmación.
  racafeForms::racafeConfirm(shiny::getDefaultReactiveDomain(), id_confirmar, titulo, texto,
    confirm_label = label_confirmar, cancel_label = label_cancelar, ns = ns)
}

# Guardados secundarios: congelar el formulario validado y escribir solo al confirmar ----
.accion_guardado <- function(input, session, codigo_contacto, usuario, proteger_contacto = FALSE) {
  ocupado <- shiny::reactiveVal(FALSE)
  pendiente <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$ConfirmarRegistroCancelar, { pendiente(NULL); invisible(NULL) })
  shiny::observeEvent(input$ConfirmarRegistroAceptar, {
    if (!isTRUE(input$ConfirmarRegistroAceptar)) { pendiente(NULL); return(invisible(NULL)) }
    solicitud <- pendiente()
    shiny::req(solicitud, !ocupado())
    pendiente(NULL)
    if (!identical(solicitud$codigo, codigo_contacto()) || !identical(solicitud$usuario, usuario())) {
      racafeForms::racafeNotify(title = "La entidad o el usuario cambió. Revise el registro nuevamente.",
        type = "warning", session = session)
      return(invisible(NULL))
    }
    if (isTRUE(proteger_contacto)) {
      etapa <- tryCatch(obtener_etapa_contacto(codigo_contacto()), error = function(e) NA_character_)
      if (length(etapa) != 1L || is.na(etapa) || identical(etapa, "CLIENTE")) {
        racafeForms::racafeNotify(title = "Los datos de contacto del cliente no se pueden modificar aquí.",
          type = "warning", session = session)
        return(invisible(NULL))
      }
    }
    actuales <- shiny::reactiveValuesToList(input)
    campos <- grep("^(Campo|Direccion)", names(solicitud$valores), value = TRUE)
    if (!identical(solicitud$valores[campos], actuales[campos])) {
      racafeForms::racafeNotify(session, title = "Los datos cambiaron. Revise y confirme nuevamente.", type = "warning")
      return(invisible(NULL))
    }
    if (!is.null(solicitud$validar) && !solicitud$validar()) return(invisible(NULL))
    ocupado(TRUE); on.exit(ocupado(FALSE), add = TRUE)
    tryCatch({
      eval(solicitud$expresion, solicitud$entorno)
      .pr_invalidar(solicitud$tablas)
    }, error = function(e) {
      .ManejarErrorAccion(e, solicitud$titulo, usuario(), codigo_contacto())
    })
  }, ignoreInit = TRUE)
  shiny::observeEvent(list(codigo_contacto(), input$FormularioListo), pendiente(NULL), priority = 30)
  function(expresion, titulo, validar = NULL, tablas = NULL) {
    if (ocupado() || (!is.null(validar) && !validar())) return(invisible(NULL))
    shiny::req(codigo_contacto(), usuario())
    valores <- shiny::reactiveValuesToList(input)
    entorno <- list2env(list(input = valores), parent = parent.frame())
    pendiente(list(expresion = substitute(expresion), entorno = entorno, codigo = codigo_contacto(),
      usuario = usuario(), titulo = titulo, validar = validar, valores = valores, tablas = tablas))
    .accion_modal_confirmacion(session$ns, titulo, "¿Desea confirmar esta modificación del registro?",
      "ConfirmarRegistroCancelar", "ConfirmarRegistroAceptar", "Confirmar", "check")
  }
}

.accion_validar <- function(condiciones) {
  errores <- is.na(condiciones) | condiciones
  if (any(errores)) {
    sapply(names(condiciones)[errores], function(mensaje) racafeForms::racafeNotify(
      title = mensaje, type = "error", session = shiny::getDefaultReactiveDomain()))
  }
  !any(errores)
}
.accion_correo_invalido <- function(correo) {
  correo <- trimws(as.character(correo))
  if (!length(correo) || is.na(correo) || !nzchar(correo)) return(FALSE)
  !grepl("^[^[:space:]@]+@[^[:space:]@]+[.][^[:space:]@]+$", correo)
}

# Precargar los controles después de su binding en el navegador ----
.accion_formulario_ui <- function(id, ...) {
  shiny::tags$div(`data-crm-form-ready` = shiny::NS(id)("FormularioListo"), ...)
}
.accion_opciones <- function(clave, defecto = character()) {
  opciones <- Choices()[[clave]]
  if (is.null(opciones)) defecto else opciones
}
.accion_telefono_invalido <- function(telefono) {
  telefono <- trimws(as.character(telefono))
  if (!length(telefono) || is.na(telefono) || !nzchar(telefono)) return(FALSE)
  digitos <- gsub("[^0-9]", "", telefono)
  !grepl("^\\+?[0-9() .-]+$", telefono) || nchar(digitos) < 7L || nchar(digitos) > 15L
}

# Adaptador configurable: no realiza llamadas externas sin una configuración explícita ----
.accion_geocodificar <- function(texto = NULL, pais = "CO", place_id = NULL) {
  proveedor <- getOption("crm.geocodificador")
  if (is.null(proveedor)) return(list(status = "SIN_PROVEEDOR", sugerencias = NULL))
  if (!is.function(proveedor)) stop("crm.geocodificador debe ser una función.")
  tryCatch(proveedor(texto = texto, pais = pais, place_id = place_id),
    error = function(e) list(status = "ERROR_CONEXION", sugerencias = NULL))
}

# Validación de acciones: una instancia por grupo; limpia errores al cambiar o remontar entidad ----
.accion_validacion <- function(input, session, codigo, campos, condiciones) {
  intentada <- shiny::reactiveVal(FALSE)
  comprobar <- function() {
    esquema <- stats::setNames(lapply(unique(campos), function(id) list(label = id, kind = "select")), unique(campos))
    resultado <- racafeForms::racafeValidateForm(input, esquema, ns = session$ns)
    errores <- condiciones()
    for (i in seq_along(errores)) {
      if (is.na(errores[[i]]) || errores[[i]]) {
        campo <- unname(campos[[i]])
        resultado$errors[[campo]] <- paste(c(resultado$errors[campo], names(errores)[[i]])[
          !is.na(c(resultado$errors[campo], names(errores)[[i]]))], collapse = " ")
      }
    }
    resultado$pending <- names(resultado$errors)
    resultado$valid <- !length(resultado$pending)
    resultado
  }
  mostrar <- function(foco = FALSE) {
    x <- comprobar()
    racafeForms::racafeShowValidation(session, x, mode = "inline", focus = foco)
    x$valid
  }
  limpiar <- function() {
    intentada(FALSE)
    x <- comprobar(); x$errors <- character(); x$pending <- character(); x$valid <- TRUE
    racafeForms::racafeShowValidation(session, x, mode = "inline", focus = FALSE)
  }
  shiny::observe({ if (intentada()) mostrar() })
  shiny::observeEvent(list(codigo(), input$FormularioListo), limpiar(), priority = 20)
  list(validate = function() { intentada(TRUE); mostrar(TRUE) }, reset = limpiar)
}

# Encabezado compartido fuera de la navegación de pestañas ----
.accion_encabezado <- function(output, codigo, revision = function() .pr_fuentes()$revision()) {
  output$Encabezado <- shiny::renderUI({
    revision(); shiny::req(codigo())
    fila <- .pr_cargar("CRMNALCONTACTO")
    fila <- fila[as.character(fila$CodContacto) %in% as.character(codigo()), , drop = FALSE]
    shiny::req(nrow(fila) == 1L)
    unidades <- .crm_unidades_sesion()
    unidades <- unidades[as.character(unidades$CodContacto) %in% as.character(codigo()) |
      unidades$CliNitPpal %in% as.character(fila$PerCod), , drop = FALSE]
    if (nrow(unidades)) return(.crm_unidad_ficha(unidades))
    etapa <- obtener_etapa_contacto(codigo(), fila = fila)
    shiny::tagList(shiny::tags$h4(.titulo_identificacion(fila$PerCod[[1]], fila$PerRazSoc[[1]])),
      shiny::tags$p("Etapa vigente: ", if (!is.na(etapa)) .badge_etapa(etapa)))
  })
}

# Aceptar confirmaciones una sola vez y solo para el formulario revisado ----
.accion_confirmacion <- function(input, session, codigo, usuario) {
  solicitudes <- new.env(parent = emptyenv())
  valores <- function() {
    x <- shiny::reactiveValuesToList(input)
    x[grepl("^(Campo|ASC_|PRO_|RLE_|VIN_|GES_|REC_|DES_|OP_)", names(x)) &
      !grepl("Solicitar|Confirmar|Cancelar|Guardar|Programar", names(x))]
  }
  shiny::observeEvent(list(codigo(), input$FormularioListo), {
    rm(list = ls(solicitudes), envir = solicitudes)
  }, priority = 30)
  list(abrir = function(..., id_confirmar) {
    solicitudes[[id_confirmar]] <- list(codigo = codigo(), usuario = usuario(), valores = valores())
    .accion_modal_confirmacion(..., id_confirmar = id_confirmar)
  }, aceptar = function(id, validar = function() TRUE) {
    if (!isTRUE(input[[id]])) {
      if (exists(id, solicitudes, inherits = FALSE)) rm(list = id, envir = solicitudes)
      return(FALSE)
    }
    if (!exists(id, solicitudes, inherits = FALSE)) return(FALSE)
    solicitud <- solicitudes[[id]]; rm(list = id, envir = solicitudes)
    if (!identical(solicitud$codigo, codigo()) || !identical(solicitud$usuario, usuario()) ||
        !identical(solicitud$valores, valores())) {
      racafeForms::racafeNotify(session, title = "El formulario cambió. Revise y confirme nuevamente.", type = "warning")
      return(FALSE)
    }
    validar()
  }, cancelar = function(id) {
    if (exists(id, solicitudes, inherits = FALSE)) rm(list = id, envir = solicitudes)
  })
}

# Medición opcional de las fases de una acción, sin registrar datos comerciales ----
.accion_medir <- function(fase, expresion) {
  inicio <- proc.time()[["elapsed"]]
  on.exit({
    registrar <- getOption("crm.perfil_acciones")
    if (is.function(registrar)) tryCatch(registrar(fase = fase,
      segundos = proc.time()[["elapsed"]] - inicio), error = function(e) invisible(NULL))
  }, add = TRUE)
  eval.parent(substitute(expresion))
}

# Las tablas de PyG y clientes no comparten el nombre físico de la llave tributaria ----
.accion_por_nit <- function(tabla, nit, codigo_excluir = NULL) {
  candidatas <- switch(tabla, CRMNALCONTACTO = "PerCod", CRMNALMARLOT = c("CLIENTE", "PerCod"),
    CRMNALCLIENTE = c("CLCliNit", "CliNitPpal"), stop("Fuente de identificación no admitida."))
  esquema <- names(CargarDatos(tabla, condicion = "1=0"))
  llave <- intersect(candidatas, esquema)
  if (!length(llave)) stop(paste("La fuente", tabla, "no contiene la llave tributaria esperada."))
  condicion <- sprintf("%s = '%s'", llave[[1]], .rc_escapar_sql(nit))
  if (!is.null(codigo_excluir) && "CodContacto" %in% esquema) condicion <- paste(condicion,
    sprintf("AND CodContacto <> '%s'", .rc_escapar_sql(codigo_excluir)))
  CargarDatos(tabla, condicion = condicion)
}
.accion_fecha_hora_valida <- function(x) {
  length(x) == 1L && inherits(x, "POSIXt") && !is.na(x) && is.finite(as.numeric(x))
}

# Consultas por entidad cacheadas sin alterar las verificaciones previas a escritura ----
.accion_cargar_contacto <- function(tabla, codigo, cargar = CargarDatos) {
  if (length(codigo) != 1L || is.na(codigo) || !nzchar(as.character(codigo))) stop("Seleccione una entidad válida.")
  fuentes <- .pr_fuentes()
  consultar <- function() .crm_medir(paste0("SQL:entidad:", tabla),
    cargar(tabla, condicion = sprintf("CodContacto = '%s'", .rc_escapar_sql(codigo))))
  if (is.null(fuentes)) return(consultar())
  .pr_revision(tabla)
  if (exists(tabla, fuentes$tablas, inherits = FALSE)) {
    x <- fuentes$tablas[[tabla]]
    if ("CodContacto" %in% names(x)) return(x[as.character(x$CodContacto) %in% as.character(codigo), , drop = FALSE])
  }
  clave <- paste("entidad", tabla, codigo, sep = "|")
  if (!exists(clave, fuentes$tablas, inherits = FALSE)) {
    fuentes$tablas[[clave]] <- tryCatch(consultar(), error = function(e) {
      racafeForms::racafeNotify(shiny::getDefaultReactiveDomain(), "No fue posible cargar la información",
        "Intente actualizar. Si el problema continúa, contacte a soporte.", type = "error")
      stop(e)
    })
  }
  fuentes$tablas[[clave]]
}
