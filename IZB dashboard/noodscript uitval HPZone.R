library(tidyverse)
library(officer)
library(ggdnog)

setwd("C:/Users/a.dijkstra/OneDrive - Het Servicecentrum/Vertrouwelijke documenten/01_Bestrijden van infectieziekten/03. Noodregistratie HPZone/Nieuwe meldingen/")

inputs = list.files(".", pattern=".docx", recursive=T)

infecties = read.table(text="text,agent,scenario,groep
HVM,Enterovirus (Coxsackie / Echo),Huiduitslag/exanthemen,
Hand-voet-mondziekte,Scabies mite,Huiduitslag/exanthemen,
Gastro-enteritis,Gastroenteritis,Gastroenteritis,
Krentenbaard,Krentenbaard,Impetigo (krentenbaard),
Hepatitis B,Hepatitis B,,
Streptococcus,Streptococcal Group A, other invasive infection,Invasieve groep A-streptokokkeninfectie
Rabi,Rabies,,Rabies (Hondsdolheid)
Pneumokokken,Pneumococcal infection,,Invasieve pneumokokkenziekte,
Shigellose,Shigella spp,,Shigellose", sep=",", header=T)

parse_agent = function (str) {
  for (search in infecties$text) {
    if (str_detect(str, fixed(search, ignore_case=T))) {
      return(infecties$agent[infecties$text == search])
    }
  }
  return(str_sub(str, end=15))
}

parse_groep = function (str) {
  for (search in infecties$text) {
    if (str_detect(str, fixed(search, ignore_case=T))) {
      return(infecties$groep[infecties$text == search])
    }
  }
  return(str_sub(str, end=15))
}

parse_scenario = function (str) {
  for (search in infecties$text) {
    if (str_detect(str, fixed(search, ignore_case=T))) {
      return(infecties$scenario[infecties$text == search])
    }
  }
  return(str_sub(str, end=15))
}

keywords = c("Dienstdoende VPK/arts"="mdw", "Datum/tijd"="melddatum", "Naam/functie van melder"="melder", "Setting (bijv. KDV)"="context", "Organisatie"="bedrijf",
             "Adresgegevens"="adres", "Telefoonnummer/mailadres"="contact", "Betreffende infectieziekte"="infectie", "Omschrijving van de situatie"="omschrijving",
             "Diagnostiek gedaan of ingezet?"="diagnostiek", "Spraken van onrust, zwangere of andere relevante zaken?"="zaken", "Vervolgacties nodig"="vervolgacties",
             "Vervolg events"="vervolgevents", # situations
             "Functie"="beller_functie", "Woonplaats/postcode"="woonplaats", "Omschrijving/reden van contact"="omschrijving", "Gegeven advies"="advies",
             "Invoeren als casus"="invoeren_casus", # enquiries
             "Naam van dienstdoende VPK/arts"="mdw", "Datum/tijd melding"="melddatum", "Naam en functie melder"="melder", "Locatie melder"="locatie",
             "Melding/onderwerp melding"="infectie",
             "Beschrijf hieronder je bevindingen/gestelde vragen"=NA) # cases
cases = data.frame()
situations = data.frame()
enquiries = data.frame()
for (input in inputs) {
  melddatum = NA
  if (str_detect(input, "/")) melddatum = dmy(str_replace(input, "/.*", ""))
  
  parts = docx_summary(read_docx(input))
  content = parts$text[parts$content_type == "table cell"]
  
  data = data.frame()
  cur_field = NA
  for (i in 1:length(content)) {
    if (str_trim(content[i]) %in% c("Persoonsgegevens index", "Reden van testen")) {
      # dit zijn beginzinnen van gecombineerde cellen
      cur_field = NA
    } else if (str_trim(content[i]) == "Telnummer index/contactpersoon") {
      cur_field = "demografie"
    } else if (str_trim(content[i]) == "Patiënt op de hoogte van diagnose") {
      cur_field = "notities"
    } else if (str_trim(content[i]) %in% names(keywords)) {
      cur_field = keywords[names(keywords) == str_trim(content[i])]
    } else if (!is.na(cur_field)) {
      if (cur_field == "demografie" && str_detect(content[i], "\\d+-\\d+-\\d+")) {
        data = bind_rows(data, data.frame(field="geboortedatum", val=content[i]))
      } else if (cur_field == "demografie" && str_detect(content[i], "\\d{4}\\s{0,1}[a-zA-Z]{1}")) {
        data = bind_rows(data, data.frame(field="postcode", val=str_extract(content[i], "\\d{4}")))
      } else {
        data = bind_rows(data, data.frame(field=cur_field, val=content[i]))
      }
    }
  }
  
  data = data %>%
    pivot_wider(names_from="field", values_from="val")
  
  get_data = function (field) {
    if (field %in% colnames(data)) {
      output = data[[field]] %>% unlist() %>% str_trim()
      if (any(output == "")) output = output[output != ""]
      if (length(output) > 1) {
        return(str_c(output, collapse=", "))
      } else if (length(output) == 0) {
        return(NA)
      }
      return(output)
    }
    return(NA)
  }
  
  if (str_detect(content[1], "enquiry")) {
    # enquiry
    enquiries = bind_rows(enquiries, data.frame(startdatum=melddatum, ontvanger=get_data("mdw"), woonplaats=get_data("woonplaats"),
                                                vervolg=get_data("vervolgacties")))
  } else if (str_detect(content[1], "artikel 26")) {
    # situation
    situations = bind_rows(situations, data.frame(datum=melddatum, invoerdatum=melddatum, type="Outbreak", agent=parse_agent(get_data("infectie")),
                                                  scenario=parse_scenario(get_data("infectie")),
                                                  context=get_data("setting"), artikel26=T, zekerheid="Suspected",
                                                  postcode=str_extract(get_data("adres"), "\\d{4}"),
                                                  medewerker=get_data("mdw"), vervolg=get_data("vervolgacties"), hpzone_id=-99))
  } else if (str_detect(content[1], "casu")) {
    # case
    cases = bind_rows(cases, data.frame(datum=get_data("melddatum"), invoerdatum=melddatum, peildatum=melddatum, leeftijd=year(Sys.Date()) - year(dmy(get_data("geboortedatum"))),
                                        postcode=get_data("postcode"), agent=parse_agent(get_data("infectie")), groep=parse_groep(get_data("infectie")),
                                        diagnosezekerheid="Possible",
                                        vervolg=get_data("vervolgevents")))
  } else {
    printf("Bestand %s heeft een onbekende indeling; overgeslagen.", input)
  }
}


