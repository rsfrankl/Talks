# Builds data/geostat_cells_SE.csv.gz in the same format as geostat_cells_PT.csv.gz:
#   N, E (km, lower-left corner on the EU grid, EPSG:3035), cc, p11, p21
# Keeps 1 km cells with at least 10 residents in both 2011 and 2021.
# Run once from RStudio; downloads ~60 MB (2011) and ~200+ MB (2021).

library(data.table)

out <- "~/Documents/GitHub/Talks/Umea/data/geostat_cells_SE.csv.gz"
tmp <- tempfile(); dir.create(tmp)
options(timeout = 3600)

## 2011: GEOSTAT 1 km grid (has a country column)
z11 <- file.path(tmp, "geostat2011.zip")
download.file("https://ec.europa.eu/eurostat/cache/GISCO/geodatafiles/GEOSTAT-grid-POP-1K-2011-V2-0-1.zip",
              z11, mode = "wb")
f11 <- grep("GEOSTAT_grid_POP_1K_2011.*\\.csv$", unzip(z11, list = TRUE)$Name, value = TRUE)
unzip(z11, f11, exdir = tmp, junkpaths = TRUE)
g11 <- fread(file.path(tmp, basename(f11)))[CNTR_CODE == "SE"]
g11[, `:=`(N = as.integer(sub("^1kmN(\\d+)E\\d+$", "\\1", GRD_ID)),
           E = as.integer(sub("^1kmN\\d+E(\\d+)$", "\\1", GRD_ID)))]
g11 <- g11[, .(p11 = sum(TOT_P)), by = .(N, E)]

## 2021: Census grid (no country column needed; we join on the Swedish 2011 cells)
z21 <- file.path(tmp, "census2021.zip")
download.file("https://gisco-services.ec.europa.eu/census/2021/Eurostat_Census-GRID_2021_V2.2.zip",
              z21, mode = "wb")
lst <- unzip(z21, list = TRUE)
csvs <- lst$Name[grepl("\\.csv$", lst$Name, ignore.case = TRUE)]
if (!length(csvs)) stop("No CSV in the 2021 zip. Contents:\n", paste(lst$Name, collapse = "\n"))
f21 <- csvs[which.max(lst$Length[match(csvs, lst$Name)])]
unzip(z21, f21, exdir = tmp, junkpaths = TRUE)
g21 <- fread(file.path(tmp, basename(f21)))

idcol  <- grep("GRD_ID", names(g21), value = TRUE)[1]
popcol <- intersect(c("T", "OBS_VALUE_T", "TOT_P"), names(g21))[1]
if (is.na(idcol) || is.na(popcol))
  stop("Unexpected 2021 columns: ", paste(names(g21), collapse = ", "))

N <- as.numeric(sub(".*N(\\d+)E\\d+.*", "\\1", g21[[idcol]]))
E <- as.numeric(sub(".*N\\d+E(\\d+).*", "\\1", g21[[idcol]]))
if (median(N, na.rm = TRUE) > 1e5) { N <- N / 1000; E <- E / 1000 }   # metres -> km
g21 <- data.table(N = as.integer(N), E = as.integer(E), p21 = as.numeric(g21[[popcol]]))[
  , .(p21 = sum(p21, na.rm = TRUE)), by = .(N, E)]

## Join, filter, write
cells <- merge(g11, g21, by = c("N", "E"))[p11 >= 10 & p21 >= 10]
cells[, cc := "SE"]
setcolorder(cells, c("N", "E", "cc", "p11", "p21"))
fwrite(cells, out)

message(nrow(cells), " cells written to ", out)
print(cells[N == 4562 & E == 4827])   # Umeå centre cell: should show p11 = 3897
