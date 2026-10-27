# Build.R  (en la carpeta del proyecto)
# =====================================================================
# Compila el libro y lo deja listo para publicar en GitHub Pages.
#
#   source("Build.R")
#
# La web se genera exactamente igual que antes (render.R -> docs/). El
# PDF se genera después, en un proceso de R aparte, y se copia a
# docs/Estadistica-Empresarial.pdf, enlazado desde la portada de la web.
# =====================================================================

# ---------------------------------------------------------------------
# QUÉ GENERAR
#   generar_web: el libro HTML en docs/ (lo de siempre).
#   generar_pdf: además, la versión PDF (A4). Tarda más o menos lo mismo
#                que la web, porque vuelve a ejecutar el código.
# Para corregir erratas deprisa: generar_pdf <- FALSE (y recompilar el
# PDF antes de publicar la versión definitiva).
# ---------------------------------------------------------------------
generar_web <- TRUE
generar_pdf <- TRUE

pdf_destino <- "docs/Estadistica-Empresarial.pdf"


# =====================================================================
# Web
# =====================================================================
build_book <- function() {
  if (!file.exists("render.R")) {
    stop("No se encuentra render.R en la carpeta del proyecto.")
  }
  source("render.R", local = new.env(), encoding = "UTF-8")

  if (!dir.exists("docs")) dir.create("docs", recursive = TRUE)
  if (!file.exists("docs/.nojekyll")) file.create("docs/.nojekyll")
  invisible(TRUE)
}


# =====================================================================
# Versión PDF
# =====================================================================
build_pdf <- function(destino = pdf_destino) {

  if (!requireNamespace("tinytex", quietly = TRUE) ||
      !nzchar(Sys.which("xelatex")) && !tinytex::is_tinytex()) {
    warning("No hay LaTeX instalado: no se genera el PDF (la web sí). ",
            "Instálalo con tinytex::install_tinytex().", call. = FALSE)
    return(invisible(FALSE))
  }

  t0 <- Sys.time()
  message("\n=== Generando la versión PDF... ===")

  # El PDF se compila en una sesión de R NUEVA (proceso aparte). Si se
  # compilara en esta misma sesión, heredaría los paquetes y objetos que
  # ha cargado la web y algún capítulo podría fallar. Un fallo aquí no
  # afecta a la web, ya generada.
  rscript <- file.path(R.home("bin"), "Rscript")
  estado  <- system2(rscript,
                     c("--no-save", "--no-restore", "render.R",
                       "bookdown::pdf_book"),
                     stdout = "", stderr = "")
  ok <- identical(as.integer(estado), 0L)
  if (!ok) message("ERROR al generar el PDF (código ", estado, ").")

  pdf_generado <- "_pdf/EstadisticaEmpresarial.pdf"
  if (ok && file.exists(pdf_generado)) {
    if (!dir.exists(dirname(destino))) dir.create(dirname(destino))
    file.copy(pdf_generado, destino, overwrite = TRUE)
    mb  <- round(file.size(destino) / 1024^2, 1)
    min <- round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1)
    message(sprintf("PDF listo: %s (%s MB, %s min).", destino, mb, min))
    invisible(TRUE)
  } else {
    warning("No se ha podido generar el PDF. La web SÍ está actualizada. ",
            "Para diagnosticar, revisa _build/EstadisticaEmpresarial.log.",
            call. = FALSE)
    invisible(FALSE)
  }
}


# =====================================================================
# Ejecución
# =====================================================================
if (generar_web) build_book()
if (generar_pdf) build_pdf()
message("\nListo. Revisa el resultado y haz Commit + Push en GitHub Desktop.")
