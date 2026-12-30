.libPaths(c(Sys.getenv("R_LIBS_USER"), .libPaths()))
# Genera reportes/Entrega_3_Informe_final_APA.pdf (requiere Microsoft Edge y el paquete pdftools).
# Abrir informalidad-cusco.Rproj y ejecutar: source("scripts/05_pdf_apa.R", encoding = "UTF-8")
if (!nzchar(Sys.getenv("RSTUDIO_PANDOC"))) Sys.setenv(RSTUDIO_PANDOC = "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools")
s <- normalizePath(tempdir(), "/")
rmarkdown::render("reportes/informe_entrega3.Rmd", output_dir = s, quiet = TRUE, envir = new.env())
h <- paste(readLines(file.path(s, "informe_entrega3.html"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
extrae <- function(pat) regmatches(h, gregexpr(pat, h, perl = TRUE))[[1]]
partes <- function(x, pat) do.call(rbind, regmatches(x, regexec(pat, x, perl = TRUE)))
limpio <- function(x) trimws(gsub("\\s+", " ", gsub("<[^>]+>", "", x)))
ph <- '(?s)<div id="([^"]+)" class="section level([12])[^"]*">\\s*<h[12]>(.*?)</h[12]>'
sec <- partes(extrae(ph), ph)
tit <- function(tipo) { p <- sprintf('(?s)id="(%s-\\d+)"[^>]*>\\s*<p class="num">\\s*(.*?)\\s*</p>\\s*<p class="tit">\\s*(.*?)\\s*</p>', tipo); m <- partes(extrae(p), p); m[, 4] <- gsub("\\s+", " ", m[, 4]); m }
tb <- tit("tabla"); fg <- tit("figura")
lista <- rbind(
  data.frame(grupo = 1, id = sec[, 2], nivel = sec[, 3], texto = limpio(sec[, 4]), busca = limpio(sec[, 4])),
  data.frame(grupo = 2, id = tb[, 2], nivel = "1", texto = paste0(tb[, 3], ". ", limpio(tb[, 4])), busca = tb[, 3]),
  data.frame(grupo = 3, id = fg[, 2], nivel = "1", texto = paste0(fg[, 3], ". ", limpio(fg[, 4])), busca = fg[, 3]))
armar <- function(pag) {
  bloque <- function(g, nombre) paste0('<div class="indice"><h1>', nombre, '</h1>',
    if (g > 1) paste0('<div class="cab"><span>', if (g == 2) "Tabla" else "Figura", ' y título</span><span>Página</span></div>') else '<div class="cab"><span>Contenido</span><span>Página</span></div>',
    paste(with(lista[lista$grupo == g, ], sprintf('<div class="fila %s"><a href="#%s">%s</a><span class="pts"></span><span class="pg">%s</span></div>',
      if (g == 1) ifelse(nivel == "2", "n2", "n1") else "ne", id,
      if (g == 1) texto else sub("^((Tabla|Figura) [0-9]+)\\. (.*)$", '<b class="eti">\\1</b><span>\\3</span>', texto), pag[lista$grupo == g])), collapse = ""), '</div>')
  sub("<p>INDICES</p>", paste0(bloque(1, "Índice"), bloque(2, "Índice de tablas"), bloque(3, "Índice de figuras")), h, fixed = TRUE)
}
edge <- "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe"
pdf <- file.path(getwd(), "reportes", "Entrega_3_Informe_final_APA.pdf")
imprimir <- function(html) {
  writeLines(enc2utf8(html), file.path(s, "apa.html"), useBytes = TRUE)
  url <- paste0("file:///", gsub(" ", "%20", normalizePath(file.path(s, "apa.html"), "/", TRUE)))
  system2(edge, c("--headless", "--disable-gpu", paste0('--user-data-dir="', s, '/edgeprofile"'), "--no-pdf-header-footer",
    paste0('--print-to-pdf="', normalizePath(pdf, "/", FALSE), '"'), shQuote(url, "cmd")), stdout = FALSE, stderr = FALSE)
  Sys.sleep(2)
}
paginas <- function() {
  l <- lapply(pdftools::pdf_text(pdf), function(x) trimws(strsplit(x, "\n")[[1]]))
  ini <- which(sapply(l, function(x) "Resumen ejecutivo" %in% x))[1]
  sapply(lista$busca, function(b) {
    for (i in ini:length(l)) if (any(l[[i]] == b | (nchar(b) > 40 & startsWith(l[[i]], substr(b, 1, 40))))) return(as.character(i))
    "?" }, USE.NAMES = FALSE)
}
imprimir(armar(rep("00", nrow(lista))))
p1 <- paginas(); imprimir(armar(p1)); p2 <- paginas()
if (!identical(p1, p2)) imprimir(armar(p2))
n <- pdftools::pdf_info(pdf)$pages
cat("paginas", n, "| entradas", nrow(lista), "| sin pagina:", lista$busca[p2 == "?"], "| estable", identical(p1, p2), "\n")
