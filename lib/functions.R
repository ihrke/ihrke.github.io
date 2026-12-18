# All preprints of an author on PsyArXiv, including those published since.
# Same source as update_psyarxiv.py in the CV repo. Stops on errors, so that a
# failed request does not publish an empty page.
get_preprints_psyarxiv <- function(author_name="Matthias Mittner", author_id="osf:dwha7"){
  base <- "https://www.psyarxiv.org"
  url <- paste0(base, "/api/v1/preprints?per_page=100&q=",
                URLencode(sprintf('author:"%s"', author_name), reserved=TRUE))
  results <- list()
  while(!is.null(url)){
    r <- httr::GET(url, httr::timeout(30))
    httr::stop_for_status(r)
    page <- jsonlite::fromJSON(httr::content(r, as="text", encoding="UTF-8"), simplifyVector=FALSE)
    results <- c(results, page$results)
    nxt <- page$links[["next"]]
    url <- if(is.null(nxt)) NULL else paste0(base, nxt)
  }
  results <- keep(results, function(p){
    !identical(p$state, "withdrawn") && some(p$authors, ~identical(.x$id, author_id))
  })
  if(length(results) == 0) stop("No preprints found on PsyArXiv")

  map_dfr(results, function(p) tibble(
    title = p$title,
    doi = p$doi %||% NA_character_,
    date = as.Date(p$firstPostedAt),
    authors = list(tibble(family_name = str_remove(map_chr(p$authors, ~.x$familyName %||% ""), ",? PhD$"),
                          given_name = map_chr(p$authors, ~.x$givenName %||% ""))),
    link = sprintf("%s/preprint/%s", base, p$id),
    source = "PsyArXiv",
    published_doi = p$publicationDoi %||% NA_character_
  ))
}

get_my_osf_preprints <- function(){
  #r=httr::GET("https://api.osf.io/v2/users/dwha7/preprints/")
  #r <- rvest::read_html("https://osf.io/v2/users/dwha7/preprints/")
  r <- RCurl::getURL("https://api.osf.io/v2/users/dwha7/preprints/")
  preprint_ids=jsonlite::fromJSON(r)$data$id
  #preprint_ids=jsonlite::fromJSON(content(r, "text"))$data$id
  
  id="9v5sy_v1" # issue at OSF!
  id="u5j7s_v1"
  map_df(preprint_ids, function(id){
    print(id)
    ## get APA-style citation
    url=sprintf("https://api.osf.io/v2/preprints/%s/citation/apa/", id)
    #r1=GET(url)
    r1=RCurl::getURL(url)
    ## get details
    url=sprintf("https://api.osf.io/v2/preprints/%s/", id)
    #r2=GET(url)
    r2=RCurl::getURL(url)
    tab2=jsonlite::fromJSON(r2)#content(r2, "text"))
    ppdate=lubridate::as_date(tab2$data$attributes$date_published)
    pplink= tab2$data$links$html
    
    ## get authors
    link=tab2$data$relationships$contributors$links$related$href
    auth.tab=NULL
    while(T){ ## sometimes multiple pages (>10 authors)
      #r3=GET(link)
      r3=RCurl::getURL(link, .encoding = "utf-8")
      tab3=jsonlite::fromJSON(r3)#content(r3, "text"))
      tab3$data$embeds$users$data$attributes %>% select(family_name, middle_names, given_name) %>%
        mutate(author=sprintf("%s, %s.", family_name, str_sub(given_name, 1,1))) -> tmp
      auth.tab=bind_rows(auth.tab,tmp)
      link=tab3$links$`next`
      if(is.null(link)){
        break
      }
    }
    
    status="unknown"
    if("submitted" %in% tab2$data$attributes$tags){
      status="submitted"
    }
    if("accepted" %in% tab2$data$attributes$tags){
      status="accepted"
    }
    if("published" %in% tab2$data$attributes$tags){
      status="published"
    }
    
    
    citationstr <- tryCatch({
      jsonlite::fromJSON(r1)$data$attributes$citation  
    }, error = function(e){
      warning(sprintf("Problem in preprint id %s\nError:\n=====\n", id), e)
      ""
    })
    
    ## nice df
    tibble(
      date=ppdate,
      title=tab2$data$attributes$title,
      authors=list(auth.tab),
      #citation=jsonlite::fromJSON(content(r1, "text"))$data$attributes$citation  ,
      citation=citationstr,
      unpublished=(status!="published"),
      status=status,
      link=pplink
    )
  }) -> preprints
  return(preprints)
}

strip_curly_braces <- function(x){
  x=str_replace_all(x, "\\{", "")
  x=str_replace_all(x, "\\}", "")
  return(x)
}

# Split "Last, First" author strings from bib2df(). Unlike bib2df's
# separate_names=T, this keeps surnames of several words ("Moe Bersås") intact.
parse_bib_authors <- function(authors){
  authors <- str_trim(unlist(str_split(authors, "\\s+and\\s+")))
  tibble(last_name = str_trim(str_remove(authors, ",.*$")),
         first_name = if_else(str_detect(authors, ","),
                              str_trim(str_remove(authors, "^[^,]*,")), ""))
}

get_citation_info_dimensions <- function(dois){
  map_df(dois, function(doi){
    r=GET(glue("http://metrics-api.dimensions.ai/doi/{doi}"))
    #r=RCurl::getURL(glue("http://metrics-api.dimensions.ai/doi/{doi}"))
    if(r$status_code==404){
      tab=list(doi=doi,times_cited=0, recent_citations=0, relative_citation_ratio=0, field_citation_ratio=0)
    } else {
      tab=jsonlite::fromJSON(content(r, "text"))
    }
    as.tibble(map(tab, function(x){ifelse(is.null(x), 0, x)})) %>% select(doi,times_cited, recent_citations, relative_citation_ratio, field_citation_ratio)
  })
}


get_date_from_doi <- function(dois) {
  map_chr(dois, function(doi){
    #r=GET(glue("http://dx.doi.org/{doi}"))
    r=RCurl::getURL(glue("http://dx.doi.org/{doi}"))
    website=r #content(r,"text")
    
    # looking for this kind of thing for biorxiv
    # <meta name="citation_date" content="2020/01/01" />"
    datestr=stringr::str_match(website, 'citation_date\\" content=\\"(.+?)\\"')[1,2]
  }) %>% lubridate::date()
}

