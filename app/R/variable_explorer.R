# Read-only descriptions and coverage of the exact variable IDs in the codebook.
# No composite scores, informant variants or missing correlations are synthesized.
variable_pair_columns <- function(variable, known, effect_names) {
  first <- effect_names[startsWith(effect_names, paste0(variable, "_"))]
  last <- effect_names[endsWith(effect_names, paste0("_", variable))]
  partners <- c(substring(first, nchar(variable) + 2L),
    substr(last, 1L, nchar(last) - nchar(variable) - 1L))
  keys <- c(first, last)
  unique(keys[partners %in% known & partners != variable])
}

variable_coverage <- function(variables, data, domains) {
  known <- variables$column_name
  valid_n <- is.finite(data$n) & data$n > 3
  rows <- lapply(known, function(code) {
    keys <- variable_pair_columns(code, known, names(data))
    observed <- if (length(keys)) rowSums(!is.na(data[, keys, drop = FALSE])) > 0 else rep(FALSE, nrow(data))
    domain_keys <- vapply(setdiff(domains, code), function(x) correlation_pair_key(code, x), character(1))
    domain_keys <- intersect(domain_keys, names(data))
    domain_rows <- rep(FALSE, nrow(data))
    for (key in domain_keys) domain_rows <- domain_rows |
      (valid_n & is.finite(data[[key]]) & abs(data[[key]]) < 1)
    data.frame(column_name = code,
      articles = length(unique(data$paper_id[observed])), matrices = sum(observed),
      domain_articles = length(unique(data$paper_id[domain_rows])), domain_matrices = sum(domain_rows))
  })
  do.call(rbind, rows)
}

variable_explorer_data <- function(variables, coverage, suffixes) {
  clean <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
  subgroup <- clean(variables$broad)
  subgroup_labels <- c(BESSI = "SEB domains", BESSI_facet = "SEB facets",
    BIGFIVE = "Big Five domains", BIGFIVE_facet = "Big Five facets")
  hit <- subgroup %in% names(subgroup_labels)
  subgroup[hit] <- unname(subgroup_labels[subgroup[hit]])
  subgroup[!hit] <- gsub("_", " ", subgroup[!hit], fixed = TRUE)
  method <- rep("See codebook and article", nrow(variables))
  method[variables$broad %in% c("BESSI", "BESSI_facet")] <- "Standard self-report coding*"
  method[variables$broad == "BESSI-based tasks"] <- "Task / performance measure"
  for (s in suffixes$suffix) method[variables$suffix == s] <- suffixes$label[match(s, suffixes$suffix)]
  definition <- clean(variables$definition)
  definition[!nzchar(definition)] <- "Definition not yet coded; consult the source article."
  j <- match(variables$column_name, coverage$column_name)
  data.frame(Grouping = clean(variables$Topic), Subgroup = subgroup,
    Variable = clean(variables$label), Definition = definition, Measurement = method,
    Articles = coverage$articles[j], Matrices = coverage$matrices[j],
    `Articles with standard domains` = coverage$domain_articles[j],
    Code = variables$column_name, Synonyms = clean(variables$synonyms),
    Notes = clean(variables$notes), check.names = FALSE)
}

variable_explorer_filter <- function(data, query = NULL, groups = NULL, subgroups = NULL) {
  if (length(groups)) data <- data[data$Grouping %in% groups, , drop = FALSE]
  if (length(subgroups)) data <- data[data$Subgroup %in% subgroups, , drop = FALSE]
  if (length(query) && nzchar(trimws(query))) {
    text <- apply(data[, c("Grouping", "Subgroup", "Variable", "Definition", "Code", "Synonyms", "Notes")], 1, paste, collapse = " ")
    data <- data[grepl(tolower(trimws(query)), tolower(text), fixed = TRUE), , drop = FALSE]
  }
  data[order(tolower(data$Grouping), tolower(data$Subgroup), tolower(data$Variable), data$Code), , drop = FALSE]
}

variable_hierarchy_ui <- function(data) {
  if (!nrow(data)) return(shiny::helpText("No matching variables. Adjust the search or filters."))
  htmltools::tagList(lapply(unique(data$Grouping), function(group) {
    grouped <- data[data$Grouping == group, , drop = FALSE]
    htmltools::tags$details(class = "variable-branch",
      htmltools::tags$summary(paste0(group, " (", nrow(grouped), ")")),
      lapply(unique(grouped$Subgroup), function(subgroup) {
        rows <- grouped[grouped$Subgroup == subgroup, , drop = FALSE]
        htmltools::tags$details(class = "variable-branch",
          htmltools::tags$summary(paste0(subgroup, " (", nrow(rows), ")")),
          htmltools::tags$ul(lapply(seq_len(nrow(rows)), function(i)
            htmltools::tags$li(htmltools::tags$strong(rows$Variable[i]), " ",
              htmltools::tags$code(rows$Code[i]), htmltools::tags$p(rows$Definition[i]),
              htmltools::tags$small(paste(rows$Measurement[i], "—", rows$Articles[i],
                if (rows$Articles[i] == 1) "article with correlations" else "articles with correlations"))))))
      }))
  }))
}

meta_availability_message <- function(code, data, known, domains, domain_coverage, variants = character(), labels = NULL) {
  if (any(domain_coverage$k > 0)) return(NULL)
  keys <- variable_pair_columns(code, known, names(data))
  present <- if (length(keys)) rowSums(!is.na(data[, keys, drop = FALSE])) > 0 else rep(FALSE, nrow(data))
  if (any(present)) {
    ids <- sort(unique(as.character(data$paper_id[present])))
    paste0("No usable correlations with the five standard BESSI domains for this selection. ",
      "Correlations involving this variable are available in article", if (length(ids) > 1) "s " else " ",
      paste(ids, collapse = ", "), ". They may involve facets or other measurement methods; see Explore variables and the article notes.")
  } else {
    available_variants <- variants[vapply(variants, function(v) {
      cols <- variable_pair_columns(v, known, names(data))
      length(cols) > 0 && any(!is.na(data[, cols, drop = FALSE]))
    }, logical(1))]
    if (length(available_variants)) {
      names <- if (is.null(labels)) available_variants else unname(labels[available_variants])
      return(paste0("No reported correlations for this exact measurement code in the current selection. ",
        "Separate measurement variants have correlations: ", paste(names, collapse = ", "),
        ". Explore variables to inspect their coverage; measurement methods are kept separate."))
    }
    "No quantitative matrix contains a reported correlation involving this variable for the current filters. Check Explore variables for related components or measures. A codebook entry can also be covered only in review articles."
  }
}
