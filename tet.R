
# 1, Prüfung ob Datensätze in den Dateien Baubeginn u. Rohbaufertigstellung im AGK eingetragen wurden
# 2, Prüfung ob Datensätze in den Dateien Baubeginn u. Rohbaufertigstellung in "Nicht-Erfasst" eingetragen wurden
# 3, Prüfung ob Datensätze in den Dateien Baubeginn u. Rohbaufertigstellung in "Verzeichnissen" gespeichert wurden

# 4, Prüfung ob die BEDINGUNGEN (in Steckfield als Doku) erfüllt sind, wenn ja -> 5; wenn nein -> manuelle Bearbeitung
# 5, DAten zu Baubeginn und Rohbaufertigstellung werden autom. nach AGK geschrieben (DB update, vgl. Doku in Steckfield)


# Aufräumen und Sortieren ----

## Leeren des Zwischenspeichers
rm(list = ls())

## R Version anzeigen ----
R.version.string

## librarys einbinden ----
.libPaths(paste0("//city.net.ffm/a120/12.4/Programme/R/", substr(R.version.string, 11, 13)))
.libPaths("S:/Programme/R/4.5")

# =========================
# 0) Vorbereitung: Pakete laden, und I / O Pfad festlegen
# =========================
# Falls die Pakete noch nicht installiert sind, einmalig ausführen:
# z. B: install.packages(c("dplyr", "openxlsx", "tibble")) etc.

library(readxl)
library(openxlsx2)
library(openxlsx)
library(tidyverse)
library(dplyr)
#library(arsenal)
##library(frankfurtr)
library(stringr)
library(data.table)
library(agkr)
#library(RODBC)

##################################
#     BITTE HIER EINGABE:
##################################

# Hier Pfad und Name für I / O  anpassen und festlegen:

# Input: Baubeginn-/Rohbau-Excel als Ausgangspunkt ( = Basistabelle A, Dateiname ohne ".xlsx")
Pfad_Input_Xlsl <- "S:/Bauen und Wohnen/Gebäudedatei/S_Originaldaten/Bauaufsicht_Datenfelder/Tabellen Bauaufsicht/"
Name_Input_Xlsl <-  "Rohbaufertigstellung_01.24-09.24"  #  "Baubeginn_01.24-06.24"
# Baubeginn (TRUE) ODER Rohbaufertigstellung (FALSE):
Ist_Baubeginn <- FALSE

# Input: Nicht_erfasste_BT.xlsx
Pfad_Nicht_Erfasst <- "S:/Bauen und Wohnen/Skizze Li/"
Name_Nicht_Erfasst <- "Nicht_erfasste_BT.xlsx"

# Input: Statistikbögen im Verzeichnis; wobei Name_Jahr = Jahrgang in Format (YYYY). Momentan nur ein Jahr (12 Monate) zurück
Pfad_Boegen <- "S:/Bauen und Wohnen/Gebäudedatei/S_Originaldaten/S_Bögen/"
Boegen_Jahr <- 2025

# Output: (Ergebnis) Excel-File, standardmässig: Baubeginn-/Rohbau-Excel + "_verglichen" als Output-Name
Pfad_Output_Xlsl <- "S:/Bauen und Wohnen/Gebäudedatei/S_Originaldaten/Bauaufsicht_Datenfelder/mit R generierte Tabellen/"
Name_Output_Xlsl <- paste0(Name_Input_Xlsl, "_nach_AGK", ".xlsx")

# Schalter für Bedingungen (einzeln-einstellbar)
bedingung_switch_1 <- TRUE
bedingung_switch_2 <- TRUE

bedingung_switch_3 <- FALSE
bedingung_zeitfenster_3 <- "-6 months"

bedingung_switch_4 <- TRUE
bedingung_switch_5 <- TRUE

##################################
#      EINGABE   ENDE
##################################


# =========================
# I) Einlesen der Daten: "beginn" und "rohbau" mit "bautaetigkeiten", "nicht_erfasst" und "allebögen" abgleichen
# =========================

# Es darf hier Baubeginn oder Rohbaufertigstellung sein (= Basistabelle A)
Input_Xlsl <- read_excel(paste0(Pfad_Input_Xlsl, Name_Input_Xlsl, ".xlsx") )

#### Formatierung der Dataframes ----

# Erstellen einer Kopie um das komplette Aktenzeichen für Vergleiche nutzen zu können

Input_Xlsl$Aktenzeichenkopie <- Input_Xlsl$Aktenzeichen

# Löschen der voranstehenden Buchstaben

Input_Xlsl$Aktenzeichen <- gsub("B-", "", Input_Xlsl$Aktenzeichen)
Input_Xlsl$Aktenzeichen <- gsub("X-", "", Input_Xlsl$Aktenzeichen)
Input_Xlsl$Aktenzeichen <- gsub("GF-", "", Input_Xlsl$Aktenzeichen)

## Einlesen und Formatierung der Tabelle nicht erfasste Bautätigkeiten ----
## Die Tabelle sollte für jeden Vergleich neu generiert werden. (Dieser Hinweis übernommen aus alter Skript)

nicht_erfasst <- read_excel(paste0(Pfad_Nicht_Erfasst, Name_Nicht_Erfasst))

nicht_erfasst$Bauscheinkopie <- nicht_erfasst$Bauschein_NR

## Daten aus AGK einlesen ----

agk.bautaetigkeiten <- agk.bautaetigkeiten()

## Baubögen laden ----

# =========================
# A) 查找所有以四位数年份开头的一级子文件夹
# =========================

stopifnot(dir.exists(Pfad_Boegen))

# 获取一级子文件夹（非递归）
subdirs <- list.dirs(Pfad_Boegen, full.names = TRUE, recursive = FALSE)

# 筛选出以四位数年份开头的文件夹（如2025, 2026等）
# 使用正则表达式匹配：文件夹名称以4位数字开头
year_pattern <- "^[0-9]{4}"
year_dirs <- subdirs[grepl(year_pattern, basename(subdirs))]

# （Optional）提示信息
if (length(year_dirs) == 0) {
  message("Warnung: Keine Ordner mit vierstelliger Jahreszahl gefunden.")
} else {
  message("Gefundene Jahresordner: ", paste(basename(year_dirs), collapse = ", "))
}

# =========================
# B) 从所有符合条件的年份文件夹递归查找所有PDF文件
# =========================
pdf_files <- unlist(
  lapply(year_dirs, function(d) {
    list.files(
      path = d,
      pattern = "\\.pdf$",
      full.names = TRUE,
      recursive = TRUE,
      ignore.case = TRUE
    )
  }),
  use.names = FALSE
)

# Unique（Depikate löschen, in R, nicht in Dir）
pdf_files <- unique(pdf_files)

# =========================
# C) Ergebnisse als data.frame
# =========================

pdf_files <- pdf_files  %>%
  as.data.frame() %>%
  filter(str_ends(tolower(.), ".pdf")) %>%
  rowwise() %>%
  mutate(
    bnr = str_extract(., "[1,2][0-9][0-9][0-9]-[0-9]+-[0-9]"),
    baunr.obez = str_sub(bnr, 1,-3)
  ) %>%
  ungroup() %>%
  select(-.)
#length(pdf_files)

# =========================
# II) DREI + zusätzliche 2 Spalten erzeugen (als letzte Spalten)
# =========================

# Spaltennamen für die neu erzeugten Vergleichsspalten (frei wählbar)

colB_name <- "In_AGK"                 # Neue Spalte: "kommt in AGK vor?"
colC_name <- "In_Nicht_Erfasst"       # Neue Spalte: "kommt in Nicht_erfasst vor?"
colD_name <- "In_Boegen_Verzeichnis"  # Neue Spalte: "kommt in Boegen vor?"

colE_name <- "Status_nach_AGK"        # Neue Spalte: "Status von Updating, nach AGK DB"
colF_name <- "Vermerkungen"           # Alle Bemerkungen, sehe Dokumentaion im Ticket in Stackfield: Bedingungen"

# Vergleichs-IDs aus B/C/D vorbereiten (unique entfernt Duplikate, was schneller ist)
B_ids <- unique(as.character(agk.bautaetigkeiten$bt_baunr))
C_ids <- unique(as.character(nicht_erfasst$Bauschein_NR))
D_ids <- unique(as.character(pdf_files$bnr))

# AID: ID von Basis-Tabelle A (z.B.:beginn), die mit B(AGK), C(Nicht_Erfasst), D(Boegen) abzugleichen ist.
# AID <- beginn$Aktenzeichen

result_beginn <- Input_Xlsl %>%
  mutate(
    !!colB_name := if_else(!is.na(Aktenzeichen) & (Aktenzeichen %in% B_ids), "Ja", "Nein"),
    !!colC_name := if_else(!is.na(Aktenzeichen) & (Aktenzeichen %in% C_ids), "Ja", "Nein"),
    !!colD_name := if_else(!is.na(Aktenzeichen) & (Aktenzeichen %in% D_ids), "Ja", "Nein")
  )

# neue spalte hinzufügen
result_beginn <- result_beginn %>%
  mutate(
    Status_nach_AGK = "",
    Vermerkungen  = ""
  )

# macht disdinkt von Bautätigkeiten
agk.bautaetigkeiten_one <- agk.bautaetigkeiten %>%
  # 1)
  #filter(
  #   !is.na(bt_ident_nr), bt_ident_nr != "",
  #   !is.na(bt_strs),     bt_strs     != "",
  #   !is.na(bt_hnr),      bt_hnr      != ""
  #  ) %>%
  # 2)  bt_baunr  bt_ereig_dat
  arrange(desc(bt_baunr), desc(bt_ereig_dat), desc(bt_id)) %>%  # if no bt_id, then delete desc(bt_id)
  group_by(bt_baunr) %>%
  slice(1) %>%
  ungroup()

# grosse table erzeugt, durch join-operation
result_beginn2 <- result_beginn %>%
  left_join(
    agk.bautaetigkeiten_one,
    by = c("Aktenzeichen" = "bt_baunr")
  )

# Verbindung aufbauen:
DB_conn <- agkr:::verbindungsaufbau("test")

##### alle  Hilfsfunktionen unten:

# alle gängige daten-formate behandeln
to_date_safe <- function(x) {
  # Zweck:
  # Robustes Parsen von Datumswerten aus verschiedenen Formaten.
  # Unterstützt u.a.:
  # - "DD.MM.YYYY 00:00:00" bzw. "DD.MM.YYYY"
  # - "YYYY-MM-DD" bzw. "YYYY-MM-DD 00:00:00"
  # - "DD/MM/YYYY" (optional mit Zeitanteil)
  # - "DD.MM.YY" (zweistellige Jahreszahl, optional mit Zeitanteil)
  # - Date / POSIXct / POSIXlt
  # - Excel-Seriendatum (numerisch)
  #
  # Rückgabe:
  # - immer ein Objekt der Klasse Date
  # - bei nicht erkennbaren Formaten: NA (ohne Fehler zu werfen)
  
  # Eingabe auf Character normalisieren; Leerstring / "NA" / "NULL" / "NONE" -> NA
  x0 <- trimws(as.character(x))
  x0[x0 == "" | tolower(x0) %in% c("na", "null", "none")] <- NA_character_
  
  # Leerer Vektor oder nur NA -> Date(NA) zurückgeben
  if (length(x0) == 0L || all(is.na(x0))) return(as.Date(x0))
  
  # Falls bereits ein Datumstyp vorliegt: direkt zurückgeben
  if (inherits(x, "Date")) return(x)
  if (inherits(x, c("POSIXct", "POSIXlt"))) return(as.Date(x))
  
  # Excel-Seriendatum (falls numerisch)
  if (is.numeric(x)) return(as.Date(x, origin = "1899-12-30"))
  
  # Hilfsfunktion: ein einzelnes Element sicher parsen
  parse_one <- function(s) {
    if (is.na(s)) return(as.Date(NA))
    
    s <- trimws(s)
    
    # 1) Deutsches Format: "DD.MM.YYYY ..." oder "DD.MM.YYYY"
    if (grepl("^\\d{2}\\.\\d{2}\\.\\d{4}", s)) {
      return(as.Date(substr(s, 1, 10), format = "%d.%m.%Y"))
    }
    
    # 2) ISO-Format: "YYYY-MM-DD ..." oder "YYYY-MM-DD"
    if (grepl("^\\d{4}-\\d{2}-\\d{2}", s)) {
      return(as.Date(substr(s, 1, 10), format = "%Y-%m-%d"))
    }
    
    # 3) Slash-Format: "DD/MM/YYYY ..." oder "DD/MM/YYYY"
    if (grepl("^\\d{2}/\\d{2}/\\d{4}", s)) {
      return(as.Date(substr(s, 1, 10), format = "%d/%m/%Y"))
    }
    
    # 4) Deutsches Kurzformat: "DD.MM.YY ..." oder "DD.MM.YY"
    if (grepl("^\\d{2}\\.\\d{2}\\.\\d{2}", s)) {
      return(as.Date(substr(s, 1, 8), format = "%d.%m.%y"))
    }
    
    # Unbekanntes Format -> NA (kein Abbruch)
    as.Date(NA)
  }
  
  # Vektorisierte Anwendung (liefert Date)
  out <- vapply(x0, parse_one, FUN.VALUE = as.Date(NA))
  as.Date(out, origin = "1970-01-01")
}

# Bedingung Nr. 1: Baubeginn älter als Rohbaufertigstellung älter als Fertigstellung
bedingung_1 <- function(bb, rbf, bauf) {
  
  if(!bedingung_switch_1){
    return(list(ok = TRUE, reason = ""))
  }

  if (Ist_Baubeginn){

    if (is.na(bb)){
      return(list(ok = FALSE, reason = "E1: Datum Baubeginn ist NA"))
    }
    if (!is.na(rbf) && bb > rbf){
      return(list(ok = FALSE, reason = "E1: Rohbaufertigstellung ist älter als Baubeginn"))
    }
    if (!is.na(bauf) && bb > bauf){
      return(list(ok = FALSE, reason = "E1: Baufertigstellung ist älter als Baubeginn"))
    }

    # bei Rohbaufertigstellung:

  }else{

    if (is.na(rbf)){
      return(list(ok = FALSE, reason = "E1: Datum Rohbaufertigstellung ist NA"))
    }
    if (!is.na(bb) && bb > rbf ){
      #test <- "test1"
      return(list(ok = FALSE, reason = "E1: Rohbaufertigstellung ist älter als Baubeginn"))
    }
    if (!is.na(bauf) && rbf > bauf){
      #test <- "test2"
      return(list(ok = FALSE, reason = "E1: Baufertigstellung ist älter als Rohbaufertigstellung"))
    }

  }

  return(list(ok = TRUE, reason = ""))

}

# Bedingung Nr. 2: (vgl. dokumentation der definition)
bedingung_2 <- function(bb_wert, bb_bericht) {
  
  if(!bedingung_switch_2){
    return(list(ok = TRUE, reason = ""))
  }

  if (Ist_Baubeginn){

    if (!is.na(bb_wert) && bb_wert != ""){
      return(list(ok = FALSE, reason = "E2: Feld(Baubeginn) bereits gefüllt"))
    }

    # bei Rohbaufertigstellung:
  }else{
    if (!is.na(bb_bericht) && bb_bericht != ""){
      return(list(ok = FALSE, reason = "E2: Feld(Rohbaufertistellung) bereits gefüllt"))
    }
  }

  return(list(ok = TRUE, reason = ""))

}

# Bedingung Nr. 3: (vgl. dokumentation der definition)
bedingung_3 <- function(bb, rbf) {
  
  if(!bedingung_switch_3){
    return(list(ok = TRUE, reason = ""))
  }
  
  if (Ist_Baubeginn){
    
    if (!is.na(bb) && bb < seq.Date(Sys.Date(), by = bedingung_zeitfenster_3, length.out = 2)[2]) {
      return(list(ok = FALSE, reason = "E3: Baubeginn älter als erlaubt"))
    }
    
    # bei Rohbaufertigstellung:
  }else{
    if (!is.na(rbf) && rbf < seq.Date(Sys.Date(), by = "-6 months", length.out = 2)[2]) {
      return(list(ok = FALSE, reason = "E3: Rohbaufertigst. älter als erlaubt"))
    }
    
  }
  
  return(list(ok = TRUE, reason = ""))
  
}

# Bedingung Nr. 4: (vgl. dokumentation der definition)
bedingung_4 <- function(erloeschen) {
  
  if(!bedingung_switch_4){
    return(list(ok = TRUE, reason = ""))
  }
  
    if (!is.na(erloeschen) && erloeschen == "1") {
      return(list(ok = FALSE, reason = "E4: bereits erlöschen"))
    }
  
  return(list(ok = TRUE, reason = ""))
  
}

# Db-Updating:
durchfuehren_update_SQL <- function(Val_bt_id, Val_datum) {
  # return：list(ok = TRUE/FALSE, reason = "Grund j")
  #

  if (Ist_Baubeginn){
    SQL_S <- sprintf("UPDATE %s SET bt_baubeginn_dat = ? WHERE bt_id = ?;", "tbl_bt")
  # bei Rohbaufertigstellung:
  }else{
    SQL_S <- sprintf("UPDATE %s SET bt_baubeginnber_dat = ? WHERE bt_id = ?;", "tbl_bt")
  }

  #sql <- sprintf("UPDATE %s SET bz = ? WHERE bx = ?;", tableName)

  res <- tryCatch({
    n <- DBI::dbExecute(DB_conn, SQL_S, params = list(Val_datum, Val_bt_id))

    if (is.na(n) || n <= 0) {
      list(ok = FALSE, reason = "Error: sonsitige Fehler")
    } else if (n == 1) {
      list(ok = TRUE, reason = "erfolgreich updated")
    } else {
      # B.bx nicht unique（noch gehet）
      list(ok = TRUE, reason = "updated, aber mehr als eine Zeile updated")
    }
  }, error = function(e) {
    list(ok = FALSE, reason = paste0("Error：", conditionMessage(e)))
  })

  res
}


#####initializing: (Vorbehanlten für mögliche Änderungen - erweitbar, auch unten)

#Val_In_AGK: Ja oder Nein
#Val_In_AGK <- ""
#bauscheinr
#Bauscheinnummer <- ""
#bt_id <- ""
#dat_baubeginn
#bb <- as.Date(NA)
#dat_rohbaufertig
#rbf <- as.Date(NA)
#dat_baufertistellung
#bauf<- as.Date(NA)

# für jede einzelne Zeile:
for (i in seq_len(nrow(result_beginn2))) {

  result_beginn2_one_row <- result_beginn2[i, , drop = FALSE]

  # Hier alle nutzliche Werte aus EINER Row:
  Val_In_AGK <- result_beginn2_one_row$In_AGK
  
  # wenn in_AGK Ja: dann schau in alle Bedingungen, die im Ticket definiert sind
  if (!is.na(Val_In_AGK) && trimws(Val_In_AGK) == "Ja") {
    # bauscheinr
    Bauscheinnummer <- result_beginn2_one_row$Aktenzeichen
    # bt_id
    bt_id <- result_beginn2_one_row$bt_id
  
    # dat_baubeginn
    bb <- to_date_safe(result_beginn2_one_row$Baubeginn)
    #dat_rohbaufertig
    rbf <- to_date_safe(result_beginn2_one_row$Rohbaufertigstellung)
  
    # dat_baufertistellung
    bauf<- to_date_safe(result_beginn2_one_row$bt_bauf_dat)
  
    # Bedingung Nr. 1:
    flag_1 <- bedingung_1(bb, rbf, bauf)
    DB_or_not_1  <- flag_1$ok
    DB_text_1   <- flag_1$reason
  
    # Bedingung Nr. 2:
    bb_wert <- to_date_safe(result_beginn2_one_row$bt_baubeginn_dat)
    bb_bericht <- to_date_safe(result_beginn2_one_row$bt_baubeginnber_dat)
    
    flag_2 <- bedingung_2(bb_wert, bb_bericht)
    DB_or_not_2  <- flag_2$ok
    DB_text_2   <- flag_2$reason
    
    # Bedingung Nr. 3:
    flag_3 <- bedingung_3(bb, rbf)
    DB_or_not_3  <- flag_3$ok
    DB_text_3   <- flag_3$reason

    # Bedingung Nr. 4:
    erloeschen <- result_beginn2_one_row$bt_erlo
   
    flag_4 <- bedingung_4(erloeschen)
    DB_or_not_4  <- flag_4$ok
    DB_text_4   <- flag_4$reason
    
    # Status-Total:
    DB_or_not_total  <- DB_or_not_1 && DB_or_not_2 && DB_or_not_3 && DB_or_not_4
    
    parts <- c(DB_text_1, DB_text_2, DB_text_3, DB_text_4)
    parts <- trimws(as.character(parts))
    parts <- parts[!is.na(parts) & parts != ""]
    
    DB_text_total <- paste(parts, collapse = "; ")
    #DB_text_total   <- paste0(DB_text_1,  DB_text_2,  DB_text_3 ,  DB_text_4)

  # wenn in_AGK Ja: dann schau in alle Bedingungen, die im Ticket definiert sind
  # if (!is.na(Val_In_AGK) && trimws(Val_In_AGK) == "Ja") {

   # wenn alle bedingungen erfüllt: DB-Update
   if(DB_or_not_total){

    #val <- ifelse(
    #Ist_Baubeginn,
    #result_beginn2_one_row$Baubeginn,
    #result_beginn2_one_row$Rohbaufertigstellung
    #)

     val <- if (Ist_Baubeginn) {
       to_date_safe(result_beginn2_one_row$Baubeginn)
     } else {
       to_date_safe(result_beginn2_one_row$Rohbaufertigstellung)
     }
     
     up <- durchfuehren_update_SQL(bt_id, val)

     if (up$ok) {

      # DB_text_total   <- up$reason

     } else {
       DB_or_not_total  <- FALSE
     }
     
     DB_text_total   <- up$reason
     
   }else{

     #DB_or_not_total  <- FALSE
     #DB_text_total   <- paste0(DB_text_1, " ", DB_text_2)

   }

    # Hier für erfüllt oder nicht: markieren in table mit: ok/n_ok und begründung

    Flag <- ifelse(
      DB_or_not_total,
      "OK",
      "NOK"
    )

    result_beginn2$Status_nach_AGK[i] <- Flag
    result_beginn2$Vermerkungen[i] <- DB_text_total

    # NICHT in AGK: tut erstmal nichts, weil bereits markiert
  } else {

    result_beginn2$Status_nach_AGK[i] <- "NOK"
    result_beginn2$Vermerkungen[i] <- " "

  }

# Ende FOR-Looping
}

#### Schliessen DB-Verbindungen
DBI::dbDisconnect(DB_conn)


# =========================
# III) Export nach Excel inkl. Formatierungen
# =========================

result_beginn2 <-  dplyr::select(result_beginn2, Aktenzeichen:Vermerkungen)

file_out <- paste0(Pfad_Output_Xlsl, Name_Output_Xlsl)

# Workbook anlegen, Blatt hinzufügen, Daten schreiben
wb <- createWorkbook()
addWorksheet(wb, "Result")
writeData(wb, "Result", result_beginn2)

# Position (Spaltenindex) der neu erzeugten Spalten in result ermitteln
# (wichtig, damit Styles genau auf die richtigen Excel-Spalten angewendet werden)
colB_idx <- match(colB_name, names(result_beginn2))
colC_idx <- match(colC_name, names(result_beginn2))
colD_idx <- match(colD_name, names(result_beginn2))

colE_idx <- match(colE_name, names(result_beginn2))
colF_idx <- match(colF_name, names(result_beginn2))

# ---- 3.1 Kopfzeile formatieren: Neon-Gelb als Hintergrund + unterschiedliche Schriftfarben ----
fluorescent_yellow <- "#FFFF00"  # Neon-/Signalgelb

# optionen der Farben
blue_font  <- "#0000FF"          # Blau
brown_font <- "#8B4513"          # Braun (alternativ z.B. "#A0522D")

# Style für Spalte B (Kopfzelle)
style_header_B <- createStyle(
  fgFill = fluorescent_yellow,  # Hintergrundfarbe
  fontColour = blue_font,       # Schriftfarbe
  textDecoration = "bold",      # fett
  halign = "center"             # horizontal zentriert
)

# Style für Spalte C (Kopfzelle), analog wie oben
style_header_C <- createStyle(
  fgFill = fluorescent_yellow,
  fontColour = blue_font,
  textDecoration = "bold",
  halign = "center"
)

# Style für Spalte D (Kopfzelle), analog wie oben
style_header_D <- createStyle(
  fgFill = fluorescent_yellow,
  fontColour = blue_font,
  textDecoration = "bold",
  halign = "center"
)

# Style für Spalte E (Kopfzelle), analog wie oben
style_header_E <- createStyle(
  fgFill = fluorescent_yellow,
  fontColour = brown_font,
  textDecoration = "bold",
  halign = "center"
)

# Style für Spalte F (Kopfzelle), analog wie oben
style_header_F <- createStyle(
  fgFill = fluorescent_yellow,
  fontColour = brown_font,
  textDecoration = "bold",
  halign = "center"
)

# Kopfzeile ist in Excel Zeile 1
addStyle(wb, "Result", style_header_B, rows = 1, cols = colB_idx, stack = TRUE)
addStyle(wb, "Result", style_header_C, rows = 1, cols = colC_idx, stack = TRUE)
addStyle(wb, "Result", style_header_D, rows = 1, cols = colD_idx, stack = TRUE)

addStyle(wb, "Result", style_header_E, rows = 1, cols = colE_idx, stack = TRUE)
addStyle(wb, "Result", style_header_F, rows = 1, cols = colF_idx, stack = TRUE)

# ---- 3.2 Zellen mit Wert "F" (= "Nein") in den beiden Vergleichsspalten: hellrot markieren ----
light_red <- "#F8CBAD"  # Hellrot (noch heller: "#FCE4D6")
light_red_highlight <-"#FCE4D6"
light_grn <- "#C6EFCE" 

style_F <- createStyle(fgFill = light_red)
style_F_highlight <- createStyle(fgFill = light_red_highlight)
style_T <- createStyle(fgFill = light_grn)

# ACHTUNG: In Excel beginnt die Datentabelle erst in Zeile 2 (Zeile 1 ist Header),
# daher müssen die Zeilennummern um +1 verschoben werden.
rowsB_F <- which(result_beginn2[[colB_name]] == "Nein") + 1
rowsC_F <- which(result_beginn2[[colC_name]] == "Ja") + 1   # Ja = in Nicht_Erfasst, als Sonderfall rotmarkiert
rowsD_F <- which(result_beginn2[[colD_name]] == "Nein") + 1

rowsE_F <- which(result_beginn2[[colE_name]] != "OK") + 1   # Ja = in Nicht_Erfasst, als Sonderfall rotmarkiert
rowsE_T <- which(result_beginn2[[colE_name]] == "OK") + 1 

rowsF_F <- which(result_beginn2[[colF_name]] == "Nein") + 1

# Style nur anwenden, wenn es überhaupt Treffer gibt (sonst warnungsfrei)
if (length(rowsB_F) > 0) {
  addStyle(wb, "Result", style_F_highlight, rows = rowsB_F, cols = colB_idx, stack = TRUE)
}
if (length(rowsC_F) > 0) {
  addStyle(wb, "Result", style_F_highlight, rows = rowsC_F, cols = colC_idx, stack = TRUE)
}
if (length(rowsD_F) > 0) {
  addStyle(wb, "Result", style_F_highlight, rows = rowsD_F, cols = colD_idx, stack = TRUE)
}

# Neue Felder, mit anderer Farbe
if (length(rowsE_F) > 0) {
  addStyle(wb, "Result", style_F, rows = rowsE_F, cols = colE_idx, stack = TRUE)
}
if (length(rowsE_T) > 0) {
  addStyle(wb, "Result", style_T, rows = rowsE_T, cols = colE_idx, stack = TRUE)
}

if (length(rowsF_F) > 0) {
  addStyle(wb, "Result", style_F, rows = rowsF_F, cols = colF_idx, stack = TRUE)
}


# Workbook speichern (overwrite=TRUE überschreibt eine vorhandene Datei gleichen Namens)
saveWorkbook(wb, file_out, overwrite = TRUE)

# Ausgabe des absoluten Pfads (praktisch zum schnellen Öffnen/Prüfen)
cat("Excel-Datei erzeugt:", normalizePath(file_out), "\n")

