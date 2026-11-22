# ============================================================
#  global.R  –  Branschstatistik Dalarna (Samhällsanalys, Region Dalarna)
#  Laddas av både ui.R och server.R, FÖRE filerna i R/.
# ============================================================

# ---- Bibliotek -------------------------------------------------------------
library(shiny)
library(shinyWidgets)
library(dplyr)
library(tidyr)
library(tibble)
library(forcats)
library(purrr)
library(readr)
library(ggplot2)
library(ggiraph)
library(DBI)
library(RPostgres)
library(rdshinyappar)

# Felmeddelanden: på servern visas inga R-fel för användaren (sanitize = TRUE); felet skrivs ändå till appens logg
# (se Adminportalen, Driftstatus - Loggar). Lokalt i RStudio visas felen i klartext för att underlätta felsökning.
options(shiny.sanitize.errors = !interactive())

# ---- Delade hjälpfunktioner för Samhällsanalys Shiny-appar -----------------

# ---- Telemetri (användningsstatistik, se Adminportalen) --------------------
telemetry <- skapa_telemetry("branscher")

# ---- Lokala filer ----------------------------------------------------------
# Hjälp- och modulfiler i R/ laddas AUTOMATISKT av Shiny (>= 1.5.0), i
# bokstavsordning och efter denna fil. Inga source()-rader behövs här.
#   R/def_farger.R              färgprofil (Region Dalarna)
#   R/def_geografi.R            kommuner i Dalarna (placeholder tills databas kopplas in)
#   R/func_data.R               databas-/demodataläsning (schema mikro_db, db oppna_data)
#   R/func_data_yrke_utb.R      dataåtkomst yrke x utbildning (aggregeras i databasen)
#   R/func_diagram.R            diagramhjälpare (ggiraph)
#   R/func_diagram_yrke_utb.R   diagram för flikarna Utbildning & yrken, Matchning, Demografi
#   R/func_ui.R                 delade UI-byggstenar (nyckeltalskort med förklaring)
#   R/mod_oversikt.R            modul: flik Översikt
#   R/func_data_rutor.R         dataåtkomst rutdata (db sekretess, aggregeras till km-rutor i databasen)
#   R/mod_geografi.R            modul: flik Geografi (karta, leaflet)
#   R/mod_urval_yrke.R          gemensamma val för flikarna nedan
#   R/mod_utbildning_yrken.R    modul: flik Utbildning & yrken
#   R/mod_matchning.R           modul: flik Matchning
#   R/mod_demografi.R           modul: flik Demografi
#   R/mod_prognos.R             modul: flik Prognos (RegTop2025)
#   R/mod_behov.R               modul: flik Behov & rekrytering (RegTop2025)
#   R/func_data_regtop.R        dataåtkomst RegTop (schema regtop)
#   R/func_diagram_regtop.R     diagram för flik Prognos
#   R/mod_flik_placeholder.R    platshållarmodul för flikar som inte är byggda än
