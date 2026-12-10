#' @title Decode MARC leader and 008
#' @description Turn the coded MARC leader and field 008 into readable
#'   labels. \code{decode_marc_leader} decodes Leader/06 (type of record) and
#'   Leader/07 (bibliographic level). \code{decode_marc_008} decodes 008/06
#'   (publication status) and 008/33 (genre or other material-specific code),
#'   whose meaning depends on the material type given by the leader.
#' @param leader Character vector of MARC leaders.
#' @param field_008 Character vector of MARC 008 fields.
#' @return data.frame with one row per record.
#' @author Julia Matveeva
#' @references See citation("fennica")
#' @name decode_marc
#' @keywords utilities
#' @examples
#' decode_marc_leader("00000cam a2200000 i 4500")
NULL

#' @rdname decode_marc
#' @export
decode_marc_leader <- function(leader) {
  leader <- as.character(leader)
  data.frame(
    type_of_record      = decode_type_of_record(substr(leader, 7, 7)),
    bibliographic_level = decode_bibliographic_level(substr(leader, 8, 8)),
    stringsAsFactors = FALSE
  )
}

#' @rdname decode_marc
#' @export
decode_marc_008 <- function(field_008, leader) {
  field_008 <- as.character(field_008)
  field_008[!is.na(field_008) & trimws(field_008) == ""] <- NA
  leader <- rep_len(as.character(leader), length(field_008))
  ldr <- decode_marc_leader(leader)
  de <- decode_data_element(ldr$type_of_record, ldr$bibliographic_level)
  de[is.na(field_008)] <- NA
  code33 <- substr(field_008, 34, 34)
  data.frame(
    publication_status = decode_publication_status(substr(field_008, 7, 7)),
    data_element_008   = de,
    field_008_33       = code33,
    converted_008_33   = decode_008_33(code33, de),
    stringsAsFactors = FALSE
  )
}

# ---------------------------------------------------------------
# Internal lookup helpers (not exported)
# ---------------------------------------------------------------
# Internal helper: look up codes in a named vector
decode_lookup <- function(x, table) {
  x <- as.character(x)
  out <- unname(table[x])
  out[is.na(x)] <- NA_character_
  out
}

#' @noRd
decode_type_of_record <- function(x) {
  # Leader/06
  decode_lookup(x, c(
    a = "Language material",
    c = "Notated music",
    d = "Manuscript notated music",
    e = "Cartographic material",
    f = "Manuscript cartographic material",
    g = "Projected medium",
    i = "Nonmusical sound recording",
    j = "Musical sound recording",
    k = "Two-dimensional nonprojectable graphic",
    m = "Computer file",
    o = "Kit",
    p = "Mixed materials",
    r = "Three-dimensional artifact or naturally occurring object",
    t = "Manuscript language material"
  ))
}

#' @noRd
decode_bibliographic_level <- function(x) {
  # Leader/07
  decode_lookup(x, c(
    a = "Monographic component part",
    b = "Serial component part",
    c = "Collection",
    d = "Subunit",
    i = "Integrating resource",
    m = "Monograph/Item",
    s = "Serial"
  ))
}

#' @noRd
decode_publication_status <- function(x) {
  # 008/06
  decode_lookup(x, c(
    b = "No dates given; B.C. date involved",
    c = "Continuing resource currently published",
    d = "Continuing resource ceased publication",
    e = "Detailed date",
    i = "Inclusive dates of collection",
    k = "Range of years of bulk of collection",
    m = "Multiple dates",
    n = "Dates unknown",
    p = "Date of distribution etc",
    q = "Questionable date",
    r = "Reprint/reissue date and original date",
    s = "Single known date/probable date",
    t = "Publication date and copyright date",
    u = "Continuing resource status unknown",
    "|" = "No attempt to code"
  ))
}

#' @noRd
decode_data_element <- function(type_of_record, bibliographic_level) {
  serial_levels <- c("Serial component part", "Integrating resource", "Serial")
  text <- type_of_record %in% c("Language material", "Manuscript language material")
  out <- rep(NA_character_, length(type_of_record))
  out[text & !bibliographic_level %in% serial_levels] <- "Kirjat"
  out[text & bibliographic_level %in% serial_levels] <- "Jatkuvat julkaisut"
  out[type_of_record == "Computer file"] <- "Elektroniset aineistot"
  out[type_of_record %in% c("Cartographic material", "Manuscript cartographic material")] <- "Kartat"
  out[type_of_record %in% c("Notated music", "Manuscript notated music",
                            "Nonmusical sound recording", "Musical sound recording")] <- "Musiikki"
  out[type_of_record == "Mixed materials"] <- "Sekalaiset aineistot"
  out[type_of_record %in% c("Projected medium", "Two-dimensional nonprojectable graphic", "Kit",
                            "Three-dimensional artifact or naturally occurring object")] <- "Visuaaliset aineistot"
  out
}

#' @noRd
decode_008_33 <- function(x, data_element) {
  x <- as.character(x)
  x[x == "#"] <- " "
  kirjat <- c("0" = "Tietokirjallisuus", "1" = "Kaunokirjallisuus", d = "Draama",
              e = "Esseet", f = "Romaanit", h = "Huumori, satiiri", i = "Kirjeet",
              j = "Novellit, kertomukset", m = "Yhdistelmä", p = "Runot",
              s = "Puheet, esitelmät", u = "Tuntematon", "|" = "Ei koodattu")
  julkaisut <- c(" " = "Aakkostoa tai kirjaimistoa ei ole", a = "Latinalainen",
                 b = "Laajennettu latinalainen", c = "Kyrillinen", d = "Japanilainen",
                 e = "Kiinalainen", f = "Arabialainen", g = "Kreikkalainen",
                 h = "Heprealainen", i = "Thaimaalainen", j = "Devanagari",
                 k = "Korealainen", l = "Tamili", u = "Tuntematon", z = "Muu",
                 "|" = "Ei koodattu")
  kartat <- c(" " = "Ilmiasun erityispiirteitä ei ole määritelty", e = "Käsin piirretty",
              j = "Kuvakortti, postikortti", k = "Kalenteri", l = "Palapeli", n = "Peli",
              o = "Seinäkartta", p = "Pelikortit", r = "Irtolehtikartta", z = "Muu",
              "|" = "Ei koodattu")
  musiikki <- c(" " = "Ei transponointia", a = "Transponointi", b = "Sovitus",
                c = "Sekä transponoitu että sovitettu", n = "Soveltumaton",
                u = "Tuntematon", "|" = "Ei koodattu")
  visuaaliset <- c(a = "Taideteos, alkuperäinen", b = "Moniviestin", c = "Taidejäljennös",
                   d = "Dioraama", f = "Raina", g = "Peli", i = "Kuva", k = "Grafiikka",
                   l = "Tekninen piirustus", m = "Elokuva", n = "Kaavio",
                   o = "Sana- tai kuvakortti", p = "Mikroskoopin preparaatti", q = "Malli",
                   r = "Esine", s = "Dia", t = "Kalvo", v = "Videotallenne", w = "Lelu",
                   z = "Muu", "|" = "Ei koodattu")
  
  out <- rep(NA_character_, length(x))
  de <- data_element
  i <- which(de == "Kirjat");                out[i] <- decode_lookup(x[i], kirjat)
  i <- which(de == "Jatkuvat julkaisut");    out[i] <- decode_lookup(x[i], julkaisut)
  i <- which(de == "Kartat");                out[i] <- decode_lookup(x[i], kartat)
  i <- which(de == "Musiikki");              out[i] <- decode_lookup(x[i], musiikki)
  i <- which(de == "Visuaaliset aineistot"); out[i] <- decode_lookup(x[i], visuaaliset)
  out[which(de == "Elektroniset aineistot")] <- "e-aineisto"
  out[which(de == "Sekalaiset aineistot")] <- "Sekalaiset aineistot"
  out
}


