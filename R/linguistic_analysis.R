# =============================================================================
# linguistic_analysis.R
# Dictionary-based linguistic analysis for Perusall annotations
# Implements: CoI Cognitive Presence, Connective Density, Epistemic Hedging,
#             and Composite Critical Thinking Scoring
# References: Garrison et al. (2001), Sanders & Noordman (2000), Hyland (1998)
# =============================================================================

# Build all linguistic dictionaries as a single quanteda dictionary object
build_linguistic_dictionaries <- function() {
  quanteda::dictionary(list(
    # Community of Inquiry Cognitive Presence (Garrison, Anderson & Archer, 2001)
    coi_triggering = c(
      "i wonder", "why does", "why do", "why is", "why are", "why would",
      "how come", "what if", "is it possible", "i don't understand",
      "i do not understand", "confusing", "confused", "puzzling", "puzzled",
      "question", "surprising", "surprised", "curious", "i noticed",
      "does anyone know", "can someone explain", "what does this mean",
      "i'm confused", "doesn't make sense", "does not make sense"
    ),
    coi_exploration = c(
      "i think", "maybe", "one possibility", "from my experience",
      "i'm not sure but", "could be", "exploring", "considering",
      "for example", "in my opinion", "my perspective", "i believe",
      "it could be", "another way", "brainstorming", "different perspective",
      "some might argue", "one interpretation", "looking at this",
      "from what i know", "i read that", "according to"
    ),
    coi_integration = c(
      "building on", "connects to", "this relates to", "combining",
      "synthesizing", "the relationship between", "this supports",
      "this contradicts", "in other words", "the evidence shows",
      "together these", "integrating", "the connection between",
      "as mentioned by", "building off", "agree with", "disagree with",
      "adding to what", "to expand on", "this is similar to",
      "the pattern here", "taken together", "both points"
    ),
    coi_resolution = c(
      "in conclusion", "we can apply", "this means that", "the solution",
      "i now understand", "this resolves", "in practice", "applying this",
      "i would recommend", "going forward", "the takeaway", "to summarize",
      "the implication is", "this changes how", "i've changed my mind",
      "my understanding now", "the key insight", "ultimately"
    ),

    # Causal Connectives (Sanders & Noordman, 2000; Coh-Metrix)
    causal = c(
      "because", "therefore", "consequently", "as a result", "since",
      "thus", "hence", "due to", "leads to", "causes", "caused by",
      "so that", "in order to", "for this reason", "it follows that",
      "accordingly", "given that", "owing to", "this leads to",
      "the reason is", "resulting in", "stems from", "contributes to",
      "explains why", "that is why"
    ),

    # Contrastive / Adversative Connectives
    contrastive = c(
      "however", "although", "on the other hand", "despite",
      "nevertheless", "yet", "whereas", "in contrast", "conversely",
      "on the contrary", "even though", "notwithstanding", "regardless",
      "in spite of", "while", "at the same time", "alternatively",
      "then again", "having said that", "that said"
    ),

    # Epistemic Hedging - Hyland (1998) Taxonomy
    hedge_modal = c("may", "might", "could", "would"),
    hedge_verb = c(
      "seem", "seems", "seemed", "suggest", "suggests", "suggested",
      "indicate", "indicates", "indicated", "appear", "appears", "appeared",
      "tend", "tends", "tended", "imply", "implies", "implied"
    ),
    hedge_adjective = c(
      "possible", "likely", "probable", "apparent", "uncertain",
      "unclear", "debatable", "questionable", "tentative", "plausible"
    ),
    hedge_adverb = c(
      "perhaps", "probably", "possibly", "apparently", "presumably",
      "arguably", "seemingly", "roughly", "somewhat", "partially",
      "approximately", "generally", "typically"
    ),
    hedge_noun = c(
      "possibility", "assumption", "tendency", "likelihood",
      "probability", "estimate", "suggestion", "indication",
      "speculation", "hypothesis", "conjecture"
    ),

    # Boosters (for hedge-to-booster ratio)
    booster = c(
      "clearly", "obviously", "certainly", "definitely", "undoubtedly",
      "always", "never", "proves", "demonstrates", "without doubt",
      "of course", "absolutely", "conclusively", "undeniable",
      "without question", "unquestionably", "no doubt", "surely",
      "indeed", "in fact"
    )
  ))
}


# Batch-process all annotation texts for linguistic metrics
# Returns a tibble with one row per input text, all linguistic metric columns
calculate_linguistic_batch <- function(texts) {
  n <- length(texts)

  # Initialize result tibble with NAs
  result <- tibble(
    coi_phase = rep(NA_character_, n),
    coi_triggering = rep(NA_integer_, n),
    coi_exploration = rep(NA_integer_, n),
    coi_integration = rep(NA_integer_, n),
    coi_resolution = rep(NA_integer_, n),
    causal_count = rep(NA_integer_, n),
    causal_density = rep(NA_real_, n),
    contrastive_count = rep(NA_integer_, n),
    contrastive_density = rep(NA_real_, n),
    hedge_count = rep(NA_integer_, n),
    hedge_density = rep(NA_real_, n),
    hedge_modal = rep(NA_integer_, n),
    hedge_verb = rep(NA_integer_, n),
    hedge_adjective = rep(NA_integer_, n),
    hedge_adverb = rep(NA_integer_, n),
    hedge_noun = rep(NA_integer_, n),
    booster_count = rep(NA_integer_, n),
    hedge_booster_ratio = rep(NA_real_, n),
    critical_thinking_score = rep(NA_real_, n)
  )

  # Identify valid texts (non-NA, >= 10 characters)
  valid_idx <- which(!is.na(texts) & nchar(texts) >= 10)

  if (length(valid_idx) == 0) {
    return(result)
  }

  valid_texts <- texts[valid_idx]

  # Build dictionaries once
  dictionaries <- build_linguistic_dictionaries()

  # Create quanteda corpus and tokenize
  corp <- quanteda::corpus(valid_texts)
  toks <- quanteda::tokens(corp, remove_punct = TRUE) %>%
    quanteda::tokens_tolower()

  # Count total words per document (for density calculations)
  word_counts <- quanteda::ntoken(toks)

  # Look up dictionary matches
  dfm_result <- quanteda::dfm(toks) %>%
    quanteda::dfm_lookup(dictionary = dictionaries)

  # Convert to matrix for easy extraction
  counts <- as.matrix(dfm_result)

  # Extract counts for each category
  coi_trig <- as.integer(counts[, "coi_triggering"])
  coi_expl <- as.integer(counts[, "coi_exploration"])
  coi_intg <- as.integer(counts[, "coi_integration"])
  coi_reso <- as.integer(counts[, "coi_resolution"])

  causal_ct <- as.integer(counts[, "causal"])
  contrast_ct <- as.integer(counts[, "contrastive"])

  h_modal <- as.integer(counts[, "hedge_modal"])
  h_verb <- as.integer(counts[, "hedge_verb"])
  h_adj <- as.integer(counts[, "hedge_adjective"])
  h_adv <- as.integer(counts[, "hedge_adverb"])
  h_noun <- as.integer(counts[, "hedge_noun"])
  hedge_total <- h_modal + h_verb + h_adj + h_adv + h_noun

  booster_ct <- as.integer(counts[, "booster"])

  # Determine dominant CoI phase
  coi_matrix <- cbind(coi_trig, coi_expl, coi_intg, coi_reso)
  phase_names <- c("Triggering", "Exploration", "Integration", "Resolution")
  coi_phases <- apply(coi_matrix, 1, function(row) {
    if (all(row == 0)) return("Unclassified")
    phase_names[which.max(row)]
  })

  # Compute densities (count / total words), guard against 0 words
  safe_density <- function(count, total) {
    ifelse(total > 0, round(count / total, 4), 0)
  }

  # Compute hedge-to-booster ratio
  hb_ratio <- round(hedge_total / pmax(booster_ct, 1), 2)

  # Compute composite critical thinking score (0-100)
  ct_score <- compute_critical_thinking_score(
    coi_phases, causal_ct, contrast_ct, hedge_total, booster_ct, word_counts
  )

  # Fill result tibble at valid indices
  result$coi_phase[valid_idx] <- coi_phases
  result$coi_triggering[valid_idx] <- coi_trig
  result$coi_exploration[valid_idx] <- coi_expl
  result$coi_integration[valid_idx] <- coi_intg
  result$coi_resolution[valid_idx] <- coi_reso
  result$causal_count[valid_idx] <- causal_ct
  result$causal_density[valid_idx] <- safe_density(causal_ct, word_counts)
  result$contrastive_count[valid_idx] <- contrast_ct
  result$contrastive_density[valid_idx] <- safe_density(contrast_ct, word_counts)
  result$hedge_count[valid_idx] <- hedge_total
  result$hedge_density[valid_idx] <- safe_density(hedge_total, word_counts)
  result$hedge_modal[valid_idx] <- h_modal
  result$hedge_verb[valid_idx] <- h_verb
  result$hedge_adjective[valid_idx] <- h_adj
  result$hedge_adverb[valid_idx] <- h_adv
  result$hedge_noun[valid_idx] <- h_noun
  result$booster_count[valid_idx] <- booster_ct
  result$hedge_booster_ratio[valid_idx] <- hb_ratio
  result$critical_thinking_score[valid_idx] <- ct_score

  result
}


# Composite Critical Thinking Score (0-100)
# Four components, each 0-25 points
compute_critical_thinking_score <- function(coi_phases, causal_ct, contrast_ct,
                                            hedge_total, booster_ct, word_counts) {
  n <- length(coi_phases)

  # Component 1: CoI Integration/Resolution presence (0-25)
  coi_component <- case_when(
    coi_phases %in% c("Integration", "Resolution") ~ 25,
    coi_phases == "Exploration" ~ 12.5,
    TRUE ~ 0
  )

  # Component 2: Causal reasoning density (0-25)
  causal_dens <- ifelse(word_counts > 0, causal_ct / word_counts, 0)
  causal_component <- pmin(25, causal_dens * 500)

  # Component 3: Counterargument awareness (0-25)
  contrast_dens <- ifelse(word_counts > 0, contrast_ct / word_counts, 0)
  contrast_component <- pmin(25, contrast_dens * 500)

  # Component 4: Epistemic sophistication (0-25)
  hb_ratio <- hedge_total / pmax(booster_ct, 1)
  epistemic_component <- case_when(
    hb_ratio >= 1.5 ~ 25,
    hedge_total > 0 ~ 15,
    TRUE ~ 0
  )

  round(coi_component + causal_component + contrast_component + epistemic_component, 1)
}


# Aggregate linguistic metrics by student
aggregate_linguistic_by_student <- function(data) {
  data %>%
    filter(!is.na(critical_thinking_score)) %>%
    group_by(Student.ID) %>%
    summarise(
      n_annotations = n(),
      avg_ct_score = round(mean(critical_thinking_score, na.rm = TRUE), 1),
      avg_causal_density = round(mean(causal_density, na.rm = TRUE), 4),
      avg_contrastive_density = round(mean(contrastive_density, na.rm = TRUE), 4),
      avg_hedge_density = round(mean(hedge_density, na.rm = TRUE), 4),
      avg_hedge_booster_ratio = round(mean(hedge_booster_ratio, na.rm = TRUE), 2),
      pct_triggering = round(mean(coi_phase == "Triggering", na.rm = TRUE) * 100, 1),
      pct_exploration = round(mean(coi_phase == "Exploration", na.rm = TRUE) * 100, 1),
      pct_integration = round(mean(coi_phase == "Integration", na.rm = TRUE) * 100, 1),
      pct_resolution = round(mean(coi_phase == "Resolution", na.rm = TRUE) * 100, 1),
      .groups = "drop"
    )
}
