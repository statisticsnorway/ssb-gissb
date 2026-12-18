# -*- coding: utf-8 -*-

#' Convert addresses to coordinates
#'
#' The function `address_to_coords` can be used to find coordinates to supplied Norwegian addresses. Internet access is required as the function utilizes \href{https://ws.geonorge.no/adresser/v1/}{the Norwegian Mapping Authority’s address API}.
#'
#' If no coordinates are found for the supplied address, the address could not be matched to an address registered in \href{https://www.kartverket.no/eiendom/mine-eiendommer/om-matrikkelen}{Matrikkelen} -- Norway's official register of real property, buildings and addresses. You can search for registered addresses and properties in Kartverket's \href{https://eiendomsregisteret.kartverket.no/}{Eiendomsregisteret}.
#'
#' @details
#' Each address is first looked up in the API with the supplied zip code. An address is an exact match (`trefftype = "eksakt"`) when the zip code is identical and the address text is identical to the address registered in Matrikkelen, ignoring case, repeated spaces and spaces between the house number and the house letter (e.g. "Akersveien 26 A" and "akersveien 26A" are treated as identical).
#'
#' With `treffkrav = "nesten"`, addresses without an exact match are searched for again, first by street name and house number, then with the API's fuzzy search. A candidate is accepted as an approximate match (`trefftype = "nesten"`) when it has the same zip code and the same house number, and either
#' \itemize{
#'   \item the street name is identical, but the house letter differs (e.g. "Storgata 5" matched to "Storgata 5B"), or
#'   \item the house letter is identical, but the street name has a small spelling error (at most one edited character, or two for street names with eight or more characters).
#' }
#' A different house number is never accepted. If more than one candidate is accepted, `flere_treff` decides whether one of them is chosen (`trefftype = "nesten_flere_treff"`) or whether no coordinates are returned (`trefftype = "flere_treff"`).
#'
#' A warning listing the affected addresses is given whenever approximate matches are returned, so that they can be checked manually. Compare the columns `address` and `adresse_kartverket` to see which address each supplied address was matched to.
#'
#' The function does not stop if the API cannot be reached for some of the addresses: these get `trefftype = "api_feil"` and the error message in the column `feilmelding`. If the API cannot be reached for any of the addresses, an informative message is given and `NULL` is returned (invisibly).
#'
#' @param zip_code Character vector with zip codes. Zip codes with fewer than four digits are padded with leading zeros (e.g. `177` becomes "0177").
#' @param address Character vector with addresses (street name and house number, optionally followed by a house letter). `zip_code` and `address` must have the same length, or one of them must have length 1.
#' @param format Format of the returned object. Default value is set to “sf” (which returns an `sf` object). It is also possible set the format to “tibble” or “data.frame”.
#' @param crs_out Numeric vector with the chosen coordinate reference system (CRS). Default value is set to `CRS 25833`.
#' @param treffkrav Character string with the required match type. “eksakt” (default) only returns coordinates for exact matches. “nesten” also returns coordinates for approximate matches where the house letter differs or the street name has a small spelling error (see Details).
#' @param flere_treff Character string deciding what to do when `treffkrav = "nesten"` gives more than one approximate match for an address. “NA” (default) returns no coordinates, “forste” chooses the first match returned by the API, and “bokstav_a” chooses the match with house letter A if exactly one of the matches has house letter A (otherwise no coordinates are returned). Has no effect when `treffkrav = "eksakt"`.
#' @param timeout Maximum number of seconds to wait for a response from the API for each request. Default value is set to 20.
#'
#' @returns An object of the class given by `format`, with one row per supplied address and the following columns:
#' \describe{
#'   \item{address, zip_code}{The supplied address and zip code.}
#'   \item{kommunenummer, kommunenavn}{Municipality number and name of the matched address.}
#'   \item{ID}{Row number of the supplied address.}
#'   \item{adresse_kartverket}{The address as registered in Matrikkelen for the matched address.}
#'   \item{trefftype}{Match type: “eksakt” (exact match), “nesten” (one approximate match), “nesten_flere_treff” (several approximate matches, one chosen with `flere_treff`), “flere_treff” (several matches, no coordinates returned), “ingen_treff” (no match), “uten_koordinater” (matched address without coordinates), “ugyldig_inndata” (missing address or invalid zip code) or “api_feil” (the API could not be reached).}
#'   \item{antall_treff}{Number of exact matches, or number of approximate matches if no exact match was found and `treffkrav = "nesten"`.}
#'   \item{mulige_adresser}{Up to five possible addresses from the API (separated by “; ”) when there is no single match.}
#'   \item{feilmelding}{Error message from the API request when `trefftype = "api_feil"`.}
#'   \item{lon, lat}{Coordinates (CRS 4258) when `format` is “tibble” or “data.frame”. When `format = "sf"`, the coordinates are instead stored in the column `geometry` (with CRS `crs_out`), and addresses without coordinates get an empty point.}
#' }
#' If the API cannot be reached for any of the addresses, an informative message is given and `NULL` is returned (invisibly).
#' @export
#'
#' @examples
#' # Invalid input is flagged without contacting the API
#' address_to_coords(zip_code = "abc", address = "Schweigaards gate 10",
#'                   format = "data.frame")
#'
#' \donttest{
#' # Requires internet access. Returns NULL with a message if the API is unavailable.
#' address_to_coords(zip_code = "0185", address = "Schweigaards gate 10")
#'
#' # Several addresses, returned as a tibble
#' address_to_coords(zip_code = c("0177", "2211"),
#'                   address = c("Akersveien 26", "Otervegen 23"),
#'                   format = "tibble")
#'
#' # Allow approximate matches (here a misspelled street name).
#' # A warning lists the addresses that were not matched exactly.
#' address_to_coords(zip_code = "0177", address = "Akersvein 26",
#'                   treffkrav = "nesten", format = "tibble")
#' }
#'
#' @encoding UTF-8
address_to_coords <- function(zip_code,
                              address,
                              format = "sf",
                              crs_out = 25833,
                              treffkrav = c("eksakt", "nesten"),
                              flere_treff = c("NA", "forste", "bokstav_a"),
                              timeout = 20) {

  api_url <- "https://ws.geonorge.no/adresser/v1/sok"

  format <- match.arg(format, c("sf", "tibble", "data.frame"))
  treffkrav <- match.arg(treffkrav)
  flere_treff <- match.arg(flere_treff)

  # ------------------------------------------------------------
  # 1. Klargjør inndata
  # ------------------------------------------------------------

  if (length(address) == 0L || length(zip_code) == 0L) {
    stop("`address` and `zip_code` cannot be empty.")
  }

  n <- max(length(address), length(zip_code))

  if (!all(c(length(address), length(zip_code)) %in% c(1L, n))) {
    stop("`address` and `zip_code` must have the same length, or length 1.")
  }

  address <- rep(as.character(address), length.out = n)
  zip_code <- rep(trimws(as.character(zip_code)), length.out = n)

  gyldig_postnr <- !is.na(zip_code) &
    grepl("^[0-9]{1,4}$", zip_code)

  zip_code[gyldig_postnr] <- sprintf(
    "%04d",
    as.integer(zip_code[gyldig_postnr])
  )

  # ------------------------------------------------------------
  # 2. Hjelpefunksjoner
  # ------------------------------------------------------------

  normaliser <- function(x) {
    if (is.na(x)) return(NA_character_)

    x <- tolower(trimws(x))
    x <- gsub("[[:space:]]+", " ", x)
    x <- gsub(
      "([0-9])\\s+([[:alpha:]])$",
      "\\1\\2",
      x,
      perl = TRUE
    )

    x
  }

  felt <- function(x, navn) {
    verdi <- x[[navn]]

    if (is.null(verdi) || length(verdi) == 0L) {
      return(NA_character_)
    }

    as.character(verdi[[1]])
  }

  adressetekst_api <- function(x) {
    verdi <- felt(x, "adressetekstutenadressetilleggsnavn")

    if (is.na(verdi)) {
      verdi <- felt(x, "adressetekst")
    }

    verdi
  }

  del_adresse <- function(x) {
    if (is.na(x)) return(NULL)

    treff <- regmatches(
      x,
      regexec(
        "^(.+?)\\s+([0-9]+)\\s*([[:alpha:]]?)$",
        trimws(x),
        perl = TRUE
      )
    )[[1]]

    if (length(treff) != 4L) return(NULL)

    list(
      gatenavn = trimws(treff[2]),
      nummer = as.integer(treff[3]),
      bokstav = toupper(treff[4])
    )
  }

  hent_adresser <- function(query) {
    tryCatch({

      resp <- httr::GET(
        api_url,
        httr::accept_json(),
        httr::timeout(timeout),
        query = query
      )

      httr::stop_for_status(resp)

      innhold <- jsonlite::fromJSON(
        httr::content(
          resp,
          as = "text",
          encoding = "UTF-8"
        ),
        simplifyVector = FALSE
      )

      if (!is.list(innhold) || (!("adresser" %in% names(innhold)) && !("metadata" %in% names(innhold)))) {
        stop("Unexpected response format from the address API.")
      }

      adresser <- innhold$adresser

      if (is.null(adresser)) adresser <- list()

      list(
        ok = TRUE,
        adresser = adresser,
        feilmelding = NA_character_
      )

    }, error = function(e) {

      list(
        ok = FALSE,
        adresser = list(),
        feilmelding = conditionMessage(e)
      )
    })
  }

  er_eksakt <- function(x, adresse, postnr) {

    if (!identical(felt(x, "postnummer"), postnr)) {
      return(FALSE)
    }

    sok <- normaliser(adresse)

    identical(sok, normaliser(felt(x, "adressetekst"))) ||
      identical(sok, normaliser(adressetekst_api(x)))
  }

  er_nesten <- function(x, deler, postnr) {

    if (is.null(deler)) return(FALSE)

    if (!identical(felt(x, "postnummer"), postnr)) {
      return(FALSE)
    }

    nummer_api <- suppressWarnings(
      as.integer(felt(x, "nummer"))
    )

    # Aldri godta annet husnummer
    if (is.na(nummer_api) || nummer_api != deler$nummer) {
      return(FALSE)
    }

    gatenavn_api <- felt(x, "adressenavn")

    if (is.na(gatenavn_api)) return(FALSE)

    bokstav_api <- felt(x, "bokstav")

    if (is.na(bokstav_api)) bokstav_api <- ""

    gate_1 <- normaliser(deler$gatenavn)
    gate_2 <- normaliser(gatenavn_api)

    likt_gatenavn <- identical(gate_1, gate_2)

    lik_bokstav <- identical(
      toupper(deler$bokstav),
      toupper(bokstav_api)
    )

    maks_avstand <- if (nchar(gate_1) >= 8L) 2L else 1L

    skriveavstand <- utils::adist(gate_1, gate_2)[1, 1]

    # Godta avvik i bokstav ELLER liten stavefeil
    (likt_gatenavn && !lik_bokstav) ||
      (!likt_gatenavn &&
         lik_bokstav &&
         skriveavstand <= maks_avstand)
  }

  unike_adresser <- function(adresser) {

    if (length(adresser) == 0L) return(adresser)

    nokler <- vapply(adresser, function(x) {

      id <- felt(x, "adresseid")

      if (!is.na(id)) {
        paste0("id:", id)
      } else {
        paste0(
          "adresse:",
          normaliser(adressetekst_api(x)),
          "|",
          felt(x, "postnummer")
        )
      }

    }, character(1))

    adresser[!duplicated(nokler)]
  }

  kandidattekst <- function(adresser) {

    if (length(adresser) == 0L) return(NA_character_)

    navn <- unique(vapply(
      adresser,
      adressetekst_api,
      character(1)
    ))

    navn <- navn[!is.na(navn) & nzchar(navn)]

    if (length(navn) == 0L) return(NA_character_)

    paste(utils::head(navn, 5L), collapse = "; ")
  }

  # Velg én adresse når flere nesten-treff finnes
  velg_blant_flere <- function(adresser) {

    if (length(adresser) == 0L || flere_treff == "NA") {
      return(NULL)
    }

    if (flere_treff == "forste") {
      return(adresser[[1]])
    }

    if (flere_treff == "bokstav_a") {

      har_a <- vapply(adresser, function(x) {
        bokstav <- felt(x, "bokstav")

        !is.na(bokstav) &&
          identical(toupper(bokstav), "A")
      }, logical(1))

      # Velg A kun dersom nøyaktig én kandidat har A
      if (sum(har_a) == 1L) {
        return(adresser[[which(har_a)]])
      }
    }

    NULL
  }

  sett_treff <- function(resultat, treff, type) {

    resultat$adresse_kartverket <- felt(
      treff, "adressetekst"
    )

    if (is.na(resultat$adresse_kartverket)) {
      resultat$adresse_kartverket <- adressetekst_api(treff)
    }

    resultat$kommunenummer <- felt(treff, "kommunenummer")
    resultat$kommunenavn <- felt(treff, "kommunenavn")

    punkt <- treff$representasjonspunkt

    lon <- suppressWarnings(as.numeric(felt(punkt, "lon")))
    lat <- suppressWarnings(as.numeric(felt(punkt, "lat")))

    if (is.na(lon) || is.na(lat)) {
      resultat$trefftype <- "uten_koordinater"
    } else {
      resultat$lon <- lon
      resultat$lat <- lat
      resultat$trefftype <- type
    }

    resultat
  }

  # ------------------------------------------------------------
  # 3. Geokod én adresse
  # ------------------------------------------------------------

  geokod_en <- function(i) {

    resultat <- list(
      address = address[i],
      zip_code = zip_code[i],
      lon = NA_real_,
      lat = NA_real_,
      kommunenummer = NA_character_,
      kommunenavn = NA_character_,
      ID = as.integer(i),
      adresse_kartverket = NA_character_,
      trefftype = "ingen_treff",
      antall_treff = 0L,
      mulige_adresser = NA_character_,
      feilmelding = NA_character_
    )

    if (
      is.na(address[i]) ||
      !nzchar(trimws(address[i])) ||
      is.na(zip_code[i]) ||
      !grepl("^[0-9]{4}$", zip_code[i])
    ) {
      resultat$trefftype <- "ugyldig_inndata"
      return(resultat)
    }

    # Første søk: vanlig adressetekstsøk
    sok <- hent_adresser(list(
      postnummer = zip_code[i],
      adressetekst = trimws(address[i]),
      treffPerSide = 1000
    ))

    if (!sok$ok) {
      resultat$trefftype <- "api_feil"
      resultat$feilmelding <- sok$feilmelding
      return(resultat)
    }

    eksakte <- unike_adresser(Filter(
      function(x) er_eksakt(x, address[i], zip_code[i]),
      sok$adresser
    ))

    resultat$antall_treff <- length(eksakte)

    if (length(eksakte) == 1L) {
      return(sett_treff(
        resultat,
        eksakte[[1]],
        "eksakt"
      ))
    }

    if (length(eksakte) > 1L) {
      resultat$trefftype <- "flere_treff"
      resultat$mulige_adresser <- kandidattekst(eksakte)
      return(resultat)
    }

    resultat$mulige_adresser <- kandidattekst(sok$adresser)

    # Stopp dersom kun eksakte treff er tillatt
    if (treffkrav == "eksakt") {
      return(resultat)
    }

    # ----------------------------------------------------------
    # 4. Søk etter nesten-treff
    # ----------------------------------------------------------

    deler <- del_adresse(address[i])

    if (is.null(deler)) return(resultat)

    sok_nummer <- hent_adresser(list(
      postnummer = zip_code[i],
      adressenavn = deler$gatenavn,
      nummer = deler$nummer,
      treffPerSide = 1000
    ))

    if (!sok_nummer$ok) {
      resultat$trefftype <- "api_feil"
      resultat$feilmelding <- sok_nummer$feilmelding
      return(resultat)
    }

    kandidater <- unike_adresser(c(
      sok$adresser,
      sok_nummer$adresser
    ))

    nesten <- Filter(
      function(x) er_nesten(x, deler, zip_code[i]),
      kandidater
    )

    # Prøv fuzzysøk dersom ingen nesten-treff finnes
    if (length(nesten) == 0L) {

      sok_fuzzy <- hent_adresser(list(
        sok = address[i],
        postnummer = zip_code[i],
        fuzzy = "true",
        treffPerSide = 1000
      ))

      if (!sok_fuzzy$ok) {
        resultat$trefftype <- "api_feil"
        resultat$feilmelding <- sok_fuzzy$feilmelding
        return(resultat)
      }

      kandidater <- unike_adresser(c(
        kandidater,
        sok_fuzzy$adresser
      ))

      nesten <- Filter(
        function(x) er_nesten(x, deler, zip_code[i]),
        kandidater
      )
    }

    resultat$antall_treff <- length(nesten)

    if (length(nesten) == 1L) {
      return(sett_treff(
        resultat,
        nesten[[1]],
        "nesten"
      ))
    }

    if (length(nesten) > 1L) {

      resultat$mulige_adresser <- kandidattekst(nesten)

      # Velg eventuelt blant flere treff
      valgt <- velg_blant_flere(nesten)

      if (!is.null(valgt)) {
        return(sett_treff(
          resultat,
          valgt,
          "nesten_flere_treff"
        ))
      }

      resultat$trefftype <- "flere_treff"
      return(resultat)
    }

    resultat$mulige_adresser <- kandidattekst(kandidater)

    resultat
  }

  # ------------------------------------------------------------
  # 5. Geokod alle adresser
  # ------------------------------------------------------------

  rader <- lapply(seq_len(n), geokod_en)

  addresses_coord <- do.call(
    rbind,
    lapply(rader, function(x) {
      as.data.frame(x, stringsAsFactors = FALSE)
    })
  )

  rownames(addresses_coord) <- NULL

  # ------------------------------------------------------------
  # 6. Meldinger om API-feil og nesten-treff
  # ------------------------------------------------------------

  # Avslutt med melding (ikke feil) dersom API-et ikke svarer i det hele tatt
  sokt <- addresses_coord$trefftype != "ugyldig_inndata"
  api_feil <- addresses_coord$trefftype == "api_feil"

  if (any(sokt) && all(api_feil[sokt])) {
    message(
      "Could not retrieve coordinates from ", api_url, ": ",
      addresses_coord$feilmelding[which(api_feil)[1]],
      ". Check your internet connection or try again later. Returning NULL."
    )
    return(invisible(NULL))
  }

  if (any(api_feil)) {
    message(
      "The API could not be reached for ", sum(api_feil), " of ", n,
      " addresses (trefftype = \"api_feil\", see the column `feilmelding`)."
    )
  }

  # Advar dersom adresser er matchet med nesten-treff
  nesten_treff <- addresses_coord$trefftype %in%
    c("nesten", "nesten_flere_treff")

  if (any(nesten_treff)) {
    advarsel_linjer <- paste0(
      "  ", addresses_coord$address[nesten_treff],
      " (", addresses_coord$zip_code[nesten_treff], ") -> ",
      addresses_coord$adresse_kartverket[nesten_treff],
      ifelse(
        addresses_coord$trefftype[nesten_treff] == "nesten_flere_treff",
        " [chosen among several matches]",
        ""
      )
    )

    maks_linjer <- 10L

    if (length(advarsel_linjer) > maks_linjer) {
      advarsel_linjer <- c(
        advarsel_linjer[seq_len(maks_linjer)],
        paste0(
          "  ... and ", length(advarsel_linjer) - maks_linjer, " more."
        )
      )
    }

    warning(
      sum(nesten_treff), " of ", n,
      " addresses were not matched exactly and got coordinates from an ",
      "approximate match (trefftype \"nesten\" or \"nesten_flere_treff\"). ",
      "Check the column `adresse_kartverket`:\n",
      paste(advarsel_linjer, collapse = "\n"),
      call. = FALSE
    )
  }

  # ------------------------------------------------------------
  # 7. Returner ønsket format
  # ------------------------------------------------------------

  if (format == "sf") {

    # Bruk tom geometri dersom koordinater mangler
    geometri <- lapply(seq_len(nrow(addresses_coord)), function(i) {

      lon <- addresses_coord$lon[i]
      lat <- addresses_coord$lat[i]

      if (is.na(lon) || is.na(lat)) {
        sf::st_point()
      } else {
        sf::st_point(c(lon, lat))
      }
    })

    sf::st_geometry(addresses_coord) <- sf::st_sfc(
      geometri,
      crs = 4258
    )

    addresses_coord$lon <- NULL
    addresses_coord$lat <- NULL

    addresses_coord <- sf::st_transform(
      addresses_coord,
      crs = crs_out
    )

  } else if (format == "tibble") {

    addresses_coord <- tibble::as_tibble(
      addresses_coord
    )
  }

  return(addresses_coord)
}
