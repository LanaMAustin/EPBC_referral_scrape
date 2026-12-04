# ============================================================================
# EPBC Monitoring System - GitHub Actions Version
# Version 5.0 - Paginated scraping with seen-URL tracking
# ============================================================================

library(chromote)
library(rvest)
library(dplyr)
library(stringr)
library(tabulapdf)
library(pdftools)
library(httr)

# ============================================================================
# CONFIGURATION
# ============================================================================

CONFIG <- list(
  trigger_species = data.frame(
    scientific = c(
      "Lathamus discolor",
      "Anthochaera phrygia",
      "Thinornis cucullatus",
      "Botaurus poiciloptilus",
      "Zanda latirostris",
      "Calyptorhynchus banksii naso",
      "Zanda baudinii",
      "Numenius madagascariensis",
      "Acanthiza insularis",
      "Acanthornis magna greeniana",
      "Calyptorhynchus banksii graptogyne",
      "Leipoa ocellata",
      "Atrichornis clamosus",
      "Pezoporus flaviventris",
      "Pedionomus torquatus",
      "Erythrotriorchis radiatus",
      "Pezoporus occidentalis"
    ),
    common = c(
      "swift parrot",
      "regent honeyeater",
      "hooded plover",
      "australasian bittern",
      "carnaby's black-cockatoo",
      "forest red-tailed black-cockatoo",
      "baudin's black-cockatoo",
      "eastern curlew",
      "king island brown thornbill",
      "king island scrubtit",
      "south-eastern red-tailed black-cockatoo",
      "malleefowl",
      "noisy scrub-bird",
      "western ground parrot",
      "plains-wanderer",
      "red goshawk",
      "night parrot"
    ),
    stringsAsFactors = FALSE
  ),
  
  download_folder = "epbc_pdfs",
  tracking_file   = "data/processed_referrals.csv",
  seen_file       = "data/seen_urls.csv",
  output_folder   = "output",
  portal_url      = "https://epbcpublicportal.environment.gov.au/open-for-comments/"
)

# ============================================================================
# SEEN-URL TRACKING
# ============================================================================

load_seen_urls <- function() {
  if (file.exists(CONFIG$seen_file)) {
    read.csv(CONFIG$seen_file, stringsAsFactors = FALSE)$url
  } else {
    character()
  }
}

save_seen_urls <- function(urls) {
  dir <- dirname(CONFIG$seen_file)
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  write.csv(data.frame(url = unique(urls), stringsAsFactors = FALSE),
            CONFIG$seen_file, row.names = FALSE)
}

# ============================================================================
# FUNCTION 1: Paginated scrape of referral URLs
# ============================================================================

extract_referral_links <- function(html_content) {
  parsed <- read_html(html_content)
  hrefs  <- parsed %>% html_nodes("a") %>% html_attr("href")
  texts  <- parsed %>% html_nodes("a") %>% html_text(trim = TRUE)
  
  keep  <- !is.na(hrefs) & grepl("project-decision", hrefs, ignore.case = TRUE)
  empty <- data.frame(url = character(), link_text = character(),
                      type = character(), extracted_at = as.POSIXct(character()),
                      stringsAsFactors = FALSE)
  if (!any(keep)) return(empty)
  
  df <- data.frame(href = hrefs[keep], text = texts[keep], stringsAsFactors = FALSE)
  df <- df[order(df$text == ""), ]          # prefer links that have visible text
  df <- df[!duplicated(df$href), ]
  
  full <- ifelse(grepl("^http", df$href), df$href,
                 ifelse(grepl("^/", df$href),
                        paste0("https://epbcpublicportal.environment.gov.au", df$href),
                        paste0("https://epbcpublicportal.environment.gov.au/", df$href)))
  
  text <- ifelse(df$text == "", sub(".*id=", "", df$href), df$text)
  
  data.frame(url = full, link_text = text, type = "project",
             extracted_at = Sys.time(), stringsAsFactors = FALSE)
}

wait_for_links <- function(b, timeout = 30) {
  start <- Sys.time()
  while (as.numeric(difftime(Sys.time(), start, units = "secs")) < timeout) {
    n <- b$Runtime$evaluate(
      'document.querySelectorAll("a[href*=\\"project-decision\\"]").length'
    )$result$value
    if (!is.null(n) && n > 0) return(TRUE)
    Sys.sleep(1)
  }
  FALSE
}

wait_for_page <- function(b, target, timeout = 15) {
  start <- Sys.time()
  while (as.numeric(difftime(Sys.time(), start, units = "secs")) < timeout) {
    active <- b$Runtime$evaluate(
      'var a = document.querySelector(".jquery-bootstrap-pagination li.active a"); a ? a.getAttribute("data-page") : ""'
    )$result$value
    if (identical(as.character(active), as.character(target))) return(TRUE)
    Sys.sleep(1)
  }
  FALSE
}

click_next_page <- function(b, target_page) {
  js <- paste0('
    (function(target) {
      var root = document.querySelector(".jquery-bootstrap-pagination");
      if (!root) return "none";
      function off(a) {
        var li = a.closest("li");
        return a.getAttribute("aria-disabled") === "true" ||
               (li && /disabled/.test(li.className || ""));
      }
      var link = root.querySelector("a[data-page=\\"" + target + "\\"]");
      if (link && !off(link)) { link.click(); return "clicked"; }
      var links = Array.from(root.querySelectorAll("a"));
      var nxt = links.find(function(a) {
        var t = a.textContent.trim().toLowerCase();
        var l = (a.getAttribute("aria-label") || "").toLowerCase();
        return (t === "next" || t === ">" || t === "\\u203a" || t === "\\u00bb" ||
                l.indexOf("next") >= 0) && !off(a);
      });
      if (nxt) { nxt.click(); return "clicked"; }
      return "none";
    })(', target_page, ')')
  b$Runtime$evaluate(js)$result$value
}

scrape_epbc_urls_paginated <- function(seen_urls = character(),
                                       full_scan = FALSE,
                                       max_pages = 20) {
  cat("Starting Chrome session...\n")
  b <- ChromoteSession$new()
  
  tryCatch({
    b$Page$navigate(CONFIG$portal_url)
    b$Page$loadEventFired()
    
    if (!wait_for_links(b)) {
      cat("No referral links appeared on page 1\n")
      return(NULL)
    }
    Sys.sleep(2)
    
    all_links <- NULL
    prev_urls <- character()
    
    for (page in 1:max_pages) {
      html  <- b$Runtime$evaluate("document.documentElement.outerHTML")$result$value
      links <- extract_referral_links(html)
      cat("Page", page, "- referral links found:", nrow(links), "\n")
      
      # Stop if the page did not change (the click failed)
      if (page > 1 && setequal(links$url, prev_urls)) {
        cat("Page did not change - stopping.\n")
        break
      }
      prev_urls <- links$url
      all_links <- rbind(all_links, links)
      
      # Stop once a whole page is already processed (unless doing a full scan)
      if (!full_scan && nrow(links) > 0 && all(links$url %in% seen_urls)) {
        cat("Page", page, "has only already-processed referrals - stopping.\n")
        break
      }
      
      if (page == max_pages) break
      
      res <- click_next_page(b, page + 1)
      if (!identical(res, "clicked")) {
        cat("No next page found - reached the end.\n")
        break
      }
      if (!wait_for_page(b, page + 1)) {
        cat("Page", page + 1, "did not become active - continuing anyway.\n")
      }
      Sys.sleep(2)
    }
    
    if (is.null(all_links)) return(NULL)
    all_links <- all_links[!duplicated(all_links$url), ]
    cat("Total referral links collected:", nrow(all_links), "\n")
    return(all_links)
    
  }, error = function(e) {
    cat("Error occurred:", e$message, "\n")
    return(NULL)
  }, finally = {
    b$close()
  })
}

# ============================================================================
# FUNCTION 2: Find PDF on referral page
# ============================================================================

find_pdf_with_chromote <- function(referral_url, epbc_number) {
  
  message("Looking for PDF with browser: ", epbc_number)
  b <- ChromoteSession$new()
  
  tryCatch({
    b$Page$navigate(referral_url)
    b$Page$loadEventFired()
    Sys.sleep(5)
    
    html_content <- b$Runtime$evaluate("document.documentElement.outerHTML")$result$value
    
    pdf_pattern <- "_entity/sharepointdocumentlocation/[^\"'\\s]+\\?file=[^\"'\\s]*\\.pdf[^\"'\\s]*"
    pdf_matches <- str_extract_all(html_content, pdf_pattern)[[1]]
    
    if (length(pdf_matches) > 0) {
      clean_path <- sub("^/", "", pdf_matches[1])
      message("Found PDF")
      return(paste0("https://epbcpublicportal.environment.gov.au/", clean_path))
    }
    
    message("No PDF found")
    return(NA_character_)
    
  }, finally = {
    b$close()
  })
}

# ============================================================================
# FUNCTION 3: Process all referral pages
# ============================================================================

process_all_pdfs <- function(urls_df) {
  urls_df$pdf_url <- NA_character_
  
  for (i in seq_len(nrow(urls_df))) {
    tryCatch({
      message(paste("Processing row", i, "of", nrow(urls_df)))
      urls_df$pdf_url[i] <- find_pdf_with_chromote(urls_df$url[i], urls_df$link_text[i])
      Sys.sleep(2)
    }, error = function(e) {
      message("Error processing row ", i, ": ", e$message)
    })
  }
  
  return(urls_df)
}

# ============================================================================
# FUNCTION 4: Download PDFs
# ============================================================================

download_pdfs_for_search <- function(urls_df, download_folder = CONFIG$download_folder) {
  
  if (!dir.exists(download_folder)) {
    dir.create(download_folder, recursive = TRUE)
    message("Created folder: ", download_folder)
  }
  
  successful_downloads <- 0
  failed_downloads     <- 0
  
  for (i in seq_len(nrow(urls_df))) {
    
    if (is.na(urls_df$pdf_url[i])) {
      message("Row ", i, " (", urls_df$link_text[i], "): No PDF URL - skipping")
      failed_downloads <- failed_downloads + 1
      next
    }
    
    tryCatch({
      message("Downloading ", i, " of ", nrow(urls_df), ": ", urls_df$link_text[i])
      
      epbc_for_filename <- gsub("/", "_", urls_df$link_text[i])
      epbc_for_filename <- gsub("[^A-Za-z0-9_]", "", epbc_for_filename)
      filename          <- paste0(epbc_for_filename, "_referral.pdf")
      filepath          <- file.path(download_folder, filename)
      
      response <- GET(urls_df$pdf_url[i],
                      write_disk(filepath, overwrite = TRUE),
                      timeout(60))
      
      if (status_code(response) == 200 && file.exists(filepath)) {
        file_size <- round(file.size(filepath) / 1024, 2)
        message("Successfully downloaded: ", filename, " (", file_size, " KB)")
        successful_downloads <- successful_downloads + 1
      } else {
        message("Failed to download (HTTP ", status_code(response), "): ", urls_df$link_text[i])
        failed_downloads <- failed_downloads + 1
        if (file.exists(filepath)) file.remove(filepath)
      }
      
      Sys.sleep(2)
      
    }, error = function(e) {
      message("Error downloading ", urls_df$link_text[i], ": ", e$message)
      failed_downloads <<- failed_downloads + 1
    })
  }
  
  message("\n=== Download Summary ===")
  message("Successful: ", successful_downloads)
  message("Failed: ", failed_downloads)
  
  return(list(
    successful = successful_downloads,
    failed     = failed_downloads,
    folder     = download_folder
  ))
}

# ============================================================================
# FUNCTION 5: Extract species tables from PDF
# ============================================================================

extract_species_tables <- function(pdf_path) {
  
  empty_result <- data.frame(
    direct_impact   = character(),
    indirect_impact = character(),
    species         = character(),
    common_name     = character(),
    stringsAsFactors = FALSE
  )
  
  tryCatch({
    total_pages <- pdftools::pdf_info(pdf_path)$pages
    all_species <- empty_result
    
    for (page_num in 1:total_pages) {
      
      tables_on_page <- tryCatch({
        suppressWarnings(suppressMessages(
          tabulapdf::extract_tables(pdf_path, pages = page_num)
        ))
      }, error = function(e) list())
      
      if (length(tables_on_page) == 0) next
      
      for (tbl in tables_on_page) {
        tbl <- as.data.frame(tbl)
        if (nrow(tbl) == 0) next
        
        # CASE 1: Clean 4-column table
        if (ncol(tbl) >= 4) {
          col1 <- toupper(as.character(tbl[[1]]))
          col2 <- toupper(as.character(tbl[[2]]))
          
          if (any(col1 %in% c("YES", "NO")) && any(col2 %in% c("YES", "NO"))) {
            for (i in 1:nrow(tbl)) {
              direct   <- toupper(trimws(as.character(tbl[[1]][i])))
              indirect <- toupper(trimws(as.character(tbl[[2]][i])))
              species  <- as.character(tbl[[3]][i])
              common   <- as.character(tbl[[4]][i])
              
              if (direct %in% c("YES", "NO") && indirect %in% c("YES", "NO")) {
                all_species <- rbind(all_species, data.frame(
                  direct_impact   = direct,
                  indirect_impact = indirect,
                  species         = trimws(species),
                  common_name     = trimws(common),
                  stringsAsFactors = FALSE
                ))
              }
            }
          }
        }
        
        # CASE 2: Mangled 1-column table with \t delimiters
        if (ncol(tbl) == 1) {
          all_text <- paste(as.character(tbl[[1]]), collapse = "\n")
          
          if (grepl("(Yes|No)\t(Yes|No)\t", all_text, ignore.case = TRUE)) {
            lines <- unlist(strsplit(all_text, "\n"))
            
            for (line in lines) {
              match <- str_match(line, "(?i)^(Yes|No)\t(Yes|No)\t([^\t]+)\t(.+)$")
              
              if (!is.na(match[1, 1])) {
                all_species <- rbind(all_species, data.frame(
                  direct_impact   = toupper(trimws(match[1, 2])),
                  indirect_impact = toupper(trimws(match[1, 3])),
                  species         = trimws(match[1, 4]),
                  common_name     = trimws(match[1, 5]),
                  stringsAsFactors = FALSE
                ))
              }
            }
          }
        }
      }
    }
    # ---- Second pass: parse the plain text lines (catches rows tabulapdf drops) ----
    text_pages <- tryCatch(pdftools::pdf_text(pdf_path), error = function(e) character())
    text_lines <- trimws(unlist(strsplit(text_pages, "\n")), which = "right")
    text_match <- str_match(
      text_lines,
      "^\\s*(Yes|No)\\s{2,}(Yes|No)\\s{2,}([A-Z][a-z-]+ [a-z-]+(?: [a-z-]+)*)(?:\\s{2,}(.*))?$"
    )
    text_match <- text_match[!is.na(text_match[, 1]), , drop = FALSE]
    
    if (nrow(text_match) > 0) {
      text_rows <- data.frame(
        direct_impact   = toupper(text_match[, 2]),
        indirect_impact = toupper(text_match[, 3]),
        species         = trimws(text_match[, 4]),
        common_name     = ifelse(is.na(text_match[, 5]), "", trimws(text_match[, 5])),
        stringsAsFactors = FALSE
      )
      all_species <- rbind(all_species, text_rows)
    }
    # ---------------------------------------------------------------------------
    if (nrow(all_species) == 0) {
      message("No species found in PDF")
      return(empty_result)
    }
    
    all_species$species <- gsub("\\s+", " ", trimws(all_species$species))
    all_species <- all_species[!duplicated(all_species[, c("direct_impact", "indirect_impact", "species")]), ]
    all_species$common_name <- gsub("\\s+", " ", trimws(all_species$common_name))
    all_species <- all_species[
      !is.na(all_species$species) &
        all_species$species != "" &
        !grepl("^species$", all_species$species, ignore.case = TRUE),
    ]
    
    message("Extracted ", nrow(all_species), " species rows")
    return(all_species)
    
  }, error = function(e) {
    message("Error extracting from PDF: ", e$message)
    return(empty_result)
  })
}

# ============================================================================
# FUNCTION 6: Search for trigger species
# ============================================================================

search_trigger_species <- function(trigger_species_df = CONFIG$trigger_species,
                                   pdf_folder = CONFIG$download_folder,
                                   urls_df = NULL) {
  
  pdf_files <- list.files(pdf_folder, pattern = "\\.pdf$", full.names = TRUE)
  
  if (length(pdf_files) == 0) {
    message("No PDF files found in folder: ", pdf_folder)
    return(data.frame(
      referral_number = character(),
      trigger_species = character(),
      impact_type     = character(),
      pdf_url         = character(),
      stringsAsFactors = FALSE
    ))
  }
  
  trigger_scientific <- tolower(gsub("\\s+", " ", trimws(trigger_species_df$scientific)))
  trigger_common     <- tolower(gsub("\\s+", " ", trimws(trigger_species_df$common)))
  
  results <- data.frame(
    referral_number = character(),
    trigger_species = character(),
    impact_type     = character(),
    pdf_url         = character(),
    stringsAsFactors = FALSE
  )
  
  for (pdf_file in pdf_files) {
    
    filename        <- basename(pdf_file)
    referral_number <- gsub("_referral\\.pdf$", "", filename)
    referral_number <- gsub("_", "/", referral_number)
    
    message("Searching: ", referral_number)
    
    species_table <- extract_species_tables(pdf_file)
    
    if (nrow(species_table) == 0) {
      message("  No species tables found")
      next
    }
    
    pdf_species <- tolower(gsub("\\s+", " ", trimws(species_table$species)))
    pdf_common  <- tolower(gsub("\\s+", " ", trimws(species_table$common_name)))
    
    found_species      <- character()
    found_impact_types <- character()
    
    for (i in seq_along(trigger_scientific)) {
      
      sci_match    <- which(grepl(trigger_scientific[i], pdf_species, fixed = TRUE))
      common_match <- which(grepl(trigger_common[i],     pdf_common,  fixed = TRUE))
      matched_rows <- unique(c(sci_match, common_match))
      
      for (row_idx in matched_rows) {
        direct   <- toupper(trimws(species_table$direct_impact[row_idx]))
        indirect <- toupper(trimws(species_table$indirect_impact[row_idx]))
        
        has_direct   <- grepl("^YES", direct)
        has_indirect <- grepl("^YES", indirect)
        
        if (has_direct || has_indirect) {
          impact_type <- paste0(
            if (has_direct) "Direct" else "",
            if (has_direct && has_indirect) " & " else "",
            if (has_indirect) "Indirect" else ""
          )
          
          species_name       <- str_to_title(trigger_species_df$common[i])
          found_species      <- c(found_species, species_name)
          found_impact_types <- c(found_impact_types, impact_type)
          
          message("  FOUND: ", species_name, " - ", impact_type, " impact")
        }
      }
    }
    
    if (length(found_species) > 0) {
      pdf_url <- NA
      if (!is.null(urls_df) && "pdf_url" %in% names(urls_df) && "link_text" %in% names(urls_df)) {
        url_match <- urls_df[urls_df$link_text == referral_number, "pdf_url"]
        if (length(url_match) > 0 && !is.na(url_match[1])) pdf_url <- url_match[1]
      }
      
      results <- rbind(results, data.frame(
        referral_number = referral_number,
        trigger_species = paste(unique(found_species), collapse = ", "),
        impact_type     = paste(unique(found_impact_types), collapse = ", "),
        pdf_url         = pdf_url,
        stringsAsFactors = FALSE
      ))
    }
  }
  
  message("\n=== Search Summary ===")
  message("PDFs searched: ", length(pdf_files))
  message("Referrals with trigger species: ", nrow(results))
  
  return(results)
}

# ============================================================================
# FUNCTIONS 7-9: Tracking of processed referrals
# ============================================================================

load_processed_referrals <- function() {
  if (file.exists(CONFIG$tracking_file)) {
    df <- read.csv(CONFIG$tracking_file, stringsAsFactors = FALSE)
    if (!"impact_type"     %in% names(df)) df$impact_type     <- NA
    if (!"referral_number" %in% names(df)) df$referral_number <- character()
    if (!"trigger_species" %in% names(df)) df$trigger_species <- character()
    if (!"pdf_url"         %in% names(df)) df$pdf_url         <- character()
    if (!"date_processed"  %in% names(df)) df$date_processed  <- character()
    return(df)
  } else {
    return(data.frame(
      referral_number = character(),
      trigger_species = character(),
      impact_type     = character(),
      pdf_url         = character(),
      date_processed  = character(),
      stringsAsFactors = FALSE
    ))
  }
}

save_processed_referrals <- function(processed_df) {
  data_dir <- dirname(CONFIG$tracking_file)
  if (!dir.exists(data_dir)) dir.create(data_dir, recursive = TRUE)
  write.csv(processed_df, CONFIG$tracking_file, row.names = FALSE)
}

identify_new_referrals <- function(current_results, processed_referrals) {
  if (nrow(current_results) == 0) {
    return(data.frame(
      referral_number = character(),
      trigger_species = character(),
      impact_type     = character(),
      pdf_url         = character(),
      stringsAsFactors = FALSE
    ))
  }
  if (nrow(processed_referrals) == 0) return(current_results)
  
  return(current_results[
    !current_results$referral_number %in% processed_referrals$referral_number,
  ])
}

# ============================================================================
# FUNCTION 10: Create text output
# ============================================================================

create_text_output <- function(referrals_df, output_folder = CONFIG$output_folder) {
  
  if (!dir.exists(output_folder)) dir.create(output_folder, recursive = TRUE)
  
  output_file <- file.path(output_folder, "new_epbc_referrals.txt")
  
  if (nrow(referrals_df) == 0) {
    writeLines(
      c(
        paste("EPBC Referrals Update -", format(Sys.Date(), "%d %B %Y")),
        "",
        "No new referrals containing trigger species found."
      ),
      output_file
    )
  } else {
    header <- c(
      paste("EPBC Referrals Update -", format(Sys.Date(), "%d %B %Y")),
      paste("Found", nrow(referrals_df), "new referral(s) with trigger species"),
      "Note: referrals are open for comment for 10 business days",
      "",
      paste(rep("-", 80), collapse = ""),
      sprintf("%-20s %-40s %-15s", "Referral Number", "Trigger Species", "Impact Type"),
      paste(rep("-", 80), collapse = "")
    )
    
    rows <- sprintf("%-20s %-40s %-15s",
                    referrals_df$referral_number,
                    referrals_df$trigger_species,
                    referrals_df$impact_type)
    
    writeLines(c(header, rows), output_file)
  }
  
  cat("Created output file:", output_file, "\n")
  return(output_file)
}

# ============================================================================
# MAIN FUNCTION
# ============================================================================

run_epbc_monitoring <- function() {
  
  cat("=== EPBC TRIGGER SPECIES MONITORING ===\n")
  cat("Started at:", as.character(Sys.time()), "\n\n")
  
  # Clear PDFs from previous run
  if (dir.exists(CONFIG$download_folder)) {
    old_files <- list.files(CONFIG$download_folder, pattern = "\\.pdf$", full.names = TRUE)
    if (length(old_files) > 0) {
      file.remove(old_files)
      cat("Cleared", length(old_files), "old PDF files\n")
    }
  }
  
  processed_referrals <- load_processed_referrals()
  cat("Loaded", nrow(processed_referrals), "previously processed referrals\n")
  
  seen_urls <- load_seen_urls()
  cat("Loaded", length(seen_urls), "previously seen referral URLs\n")
  
  full_scan <- identical(Sys.getenv("FULL_SCAN"), "true")
  cat("Full scan:", full_scan, "\n")
  
  # Step 1: Scrape referral URLs (all pages needed)
  cat("\n1. Scraping EPBC referral URLs...\n")
  urls <- scrape_epbc_urls_paginated(seen_urls = seen_urls, full_scan = full_scan)
  if (is.null(urls)) stop("Failed to scrape URLs from EPBC portal")
  
  urls <- urls[!urls$url %in% seen_urls, ]
  cat("New referrals to process:", nrow(urls), "\n")
  
  if (nrow(urls) == 0) {
    cat("Nothing new to process.\n")
    create_text_output(data.frame(referral_number = character(),
                                  trigger_species = character(),
                                  impact_type     = character()))
    return(invisible(NULL))
  }
  
  # Step 2: Find PDF URLs
  cat("\n2. Finding PDF URLs for each referral...\n")
  urls_with_pdfs <- process_all_pdfs(urls)
  cat("Found", sum(!is.na(urls_with_pdfs$pdf_url)), "PDF URLs\n")
  
  # Step 3: Download PDFs
  cat("\n3. Downloading PDFs...\n")
  download_result <- download_pdfs_for_search(urls_with_pdfs, CONFIG$download_folder)
  if (download_result$successful == 0) stop("No PDFs were successfully downloaded")
  cat("Successfully downloaded", download_result$successful, "PDFs\n")
  
  # Step 4: Search for trigger species
  cat("\n4. Searching for trigger species...\n")
  current_results <- search_trigger_species(
    trigger_species_df = CONFIG$trigger_species,
    pdf_folder         = CONFIG$download_folder,
    urls_df            = urls_with_pdfs
  )
  cat("Found", nrow(current_results), "referrals with trigger species\n")
  
  # Mark referrals as seen (only those whose PDF was found, so failures retry)
  save_seen_urls(c(seen_urls, urls_with_pdfs$url[!is.na(urls_with_pdfs$pdf_url)]))
  
  # Step 5: Identify new referrals
  cat("\n5. Identifying new referrals...\n")
  new_referrals <- identify_new_referrals(current_results, processed_referrals)
  cat("Found", nrow(new_referrals), "NEW referrals\n")
  
  # Step 6: Create text output
  cat("\n6. Creating text output...\n")
  output_file <- create_text_output(new_referrals)
  
  # Step 7: Update tracking file
  if (nrow(new_referrals) > 0) {
    cat("\n7. Updating tracking file...\n")
    
    updated_processed <- rbind(
      processed_referrals,
      data.frame(
        referral_number = new_referrals$referral_number,
        trigger_species = new_referrals$trigger_species,
        impact_type     = new_referrals$impact_type,
        pdf_url         = new_referrals$pdf_url,
        date_processed  = as.character(Sys.Date()),
        stringsAsFactors = FALSE
      )
    )
    
    save_processed_referrals(updated_processed)
    cat("Updated tracking file with", nrow(new_referrals), "new referrals\n")
    cat("\nALERT: New referrals found!\n")
  } else {
    cat("\nNo new referrals found.\n")
  }
  
  # Clean up PDFs
  old_files <- list.files(CONFIG$download_folder, pattern = "\\.pdf$", full.names = TRUE)
  if (length(old_files) > 0) {
    file.remove(old_files)
    cat("Cleaned up", length(old_files), "temporary PDF files\n")
  }
  
  cat("\n=== MONITORING COMPLETE ===\n")
  cat("Finished at:", as.character(Sys.time()), "\n")
  cat("Output file:", output_file, "\n")
}

# Run
run_epbc_monitoring()
