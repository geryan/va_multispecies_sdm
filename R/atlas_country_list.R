#' Countries covered by the country atlas and country rasters
#'
#' Every country in Africa (since 2026-12-08, the user's request): the 54 UN
#' member states, plus Western Sahara, a disputed territory that GADM keeps
#' separate from Morocco. That is the 47 member states of the WHO African
#' Region (AFRO), as listed by WHO (afro.who.int), and the seven African
#' countries of the WHO Eastern Mediterranean Region (EMRO): Djibouti, Egypt,
#' Libya, Morocco, Somalia, Sudan and Tunisia. Until 2026-12-08 the list was
#' AFRO plus Djibouti, Somalia and Sudan (50). Sorted by name, which is the
#' order they appear in the country atlas.
#'
#' @return tibble with `iso3`, `country` (WHO short name) and `who_region`
#'   (NA for Western Sahara, which is not a WHO member)
#' @author geryan
#' @export
atlas_country_list <- function(){

  afro <- c(
    DZA = "Algeria",
    AGO = "Angola",
    BEN = "Benin",
    BWA = "Botswana",
    BFA = "Burkina Faso",
    BDI = "Burundi",
    CPV = "Cabo Verde",
    CMR = "Cameroon",
    CAF = "Central African Republic",
    TCD = "Chad",
    COM = "Comoros",
    COG = "Congo",
    CIV = "Côte d'Ivoire",
    COD = "Democratic Republic of the Congo",
    GNQ = "Equatorial Guinea",
    ERI = "Eritrea",
    SWZ = "Eswatini",
    ETH = "Ethiopia",
    GAB = "Gabon",
    GMB = "Gambia",
    GHA = "Ghana",
    GIN = "Guinea",
    GNB = "Guinea-Bissau",
    KEN = "Kenya",
    LSO = "Lesotho",
    LBR = "Liberia",
    MDG = "Madagascar",
    MWI = "Malawi",
    MLI = "Mali",
    MRT = "Mauritania",
    MUS = "Mauritius",
    MOZ = "Mozambique",
    NAM = "Namibia",
    NER = "Niger",
    NGA = "Nigeria",
    RWA = "Rwanda",
    STP = "Sao Tome and Principe",
    SEN = "Senegal",
    SYC = "Seychelles",
    SLE = "Sierra Leone",
    ZAF = "South Africa",
    SSD = "South Sudan",
    TGO = "Togo",
    UGA = "Uganda",
    TZA = "United Republic of Tanzania",
    ZMB = "Zambia",
    ZWE = "Zimbabwe"
  )

  emro <- c(
    DJI = "Djibouti",
    EGY = "Egypt",
    LBY = "Libya",
    MAR = "Morocco",
    SOM = "Somalia",
    SDN = "Sudan",
    TUN = "Tunisia"
  )

  other <- c(
    ESH = "Western Sahara"
  )

  out <- tibble::tibble(
    iso3 = c(
      names(afro),
      names(emro),
      names(other)
    ),
    country = c(
      unname(afro),
      unname(emro),
      unname(other)
    ),
    who_region = rep(
      c("AFRO", "EMRO", NA),
      c(length(afro), length(emro), length(other))
    )
  )

  out[order(out$country), ]

}
