# Perfil de revisión: alcance completo, sin persistencia ----
.crm_es_revisor <- function(usuario) {
  if (length(usuario) != 1L || is.na(usuario)) return(FALSE)
  clave <- toupper(trimws(as.character(usuario)))
  clave %in% c("MJSANCHEZ", "MJSANCHEZ@RACAFE.COM")
}

.crm_solo_lectura <- function(session = shiny::getDefaultReactiveDomain()) {
  !is.null(session) && .crm_es_revisor(session$user)
}

.crm_exigir_escritura <- function(session = shiny::getDefaultReactiveDomain()) {
  if (.crm_solo_lectura(session)) {
    stop("El perfil de revisión solo permite consultar. No se guardó ningún cambio.", call. = FALSE)
  }
  invisible(TRUE)
}

.crm_agregar_datos <- function(...) {
  .crm_exigir_escritura()
  racafeBD::AgregarDatos(...)
}

.crm_reemplazar_datos <- function(...) {
  .crm_exigir_escritura()
  racafeBD::ReemplazarDatos(...)
}

.crm_db_execute <- function(...) {
  .crm_exigir_escritura()
  DBI::dbExecute(...)
}

.crm_db_write_table <- function(...) {
  .crm_exigir_escritura()
  DBI::dbWriteTable(...)
}

.crm_revision_ui <- function() {
  shiny::tagList(
    shiny::tags$div(class = "alert alert-info", role = "status", style = "margin:10px;",
      shiny::icon("eye"), " Perfil de revisión: acceso completo de consulta. No se permite guardar ni modificar datos."),
    shiny::tags$script(shiny::HTML("(function(){
      var patron= new RegExp('guardar|aplicar|registrar|eliminar|descartar|promover|reactivar|archivar|'
        +'cumplir|asignar|crear|añadir|anadir|agregar|migrar|confirmar','i');
      function revisar(){
        var selector='button,a.action-button,a.shiny-download-link,.rm-action-option,input[type=submit]';
        document.querySelectorAll(selector).forEach(function(el){
          var texto=[el.id,el.title,el.getAttribute('aria-label'),
            el.getAttribute('data-rm-action'),el.textContent].join(' ');
          if(!patron.test(texto))return;
          el.disabled=true;
          el.setAttribute('aria-disabled','true');
          el.setAttribute('data-crm-readonly','true');
          el.title='Perfil de revisión: esta acción modifica datos y no está disponible.';
        });
      }
      document.addEventListener('click',function(e){
        if(e.target.closest('[data-crm-readonly=true]')){e.preventDefault();e.stopImmediatePropagation();}
      },true);
      document.addEventListener('dragstart',function(e){e.preventDefault();},true);
      revisar();
      new MutationObserver(revisar).observe(document.body,{childList:true,subtree:true});
    })();"))
  )
}
