# ==============================================================================
# projectCTT: Classical Test Theory, Attenuation Correction & Equating Engine
# ==============================================================================

library(dplyr)
library(tidyr)
library(CTT)
library(psych)
library(equate)
library(readxl)
library(writexl)

# ------------------------------------------------------------------------------
# 1. Data Scoring & Dichotomous Conversion
# ------------------------------------------------------------------------------
score_dichotomous <- function(resp_df, key_df) {
  key_vec <- as.character(unlist(key_df[1, ]))
  names(key_vec) <- colnames(resp_df)
  
  scored_df <- resp_df %>%
    mutate(across(everything(), ~ ifelse(
      is.na(.), 0L,
      ifelse(toupper(trimws(as.character(.))) == toupper(trimws(key_vec[cur_column()])), 1L, 0L)
    ))) %>%
    as.data.frame()
  
  total_scores <- rowSums(scored_df, na.rm = TRUE)
  
  list(
    raw = as.data.frame(resp_df),
    key = key_vec,
    scored = scored_df,
    scores = total_scores
  )
}

# ------------------------------------------------------------------------------
# 2. Item Analysis, Distractor Diagnostics & Automated Decision Rules
# ------------------------------------------------------------------------------
run_ctt_calibration <- function(scored_obj,
                                p_min = 0.20, p_max = 0.80,
                                disc_min = 0.20, disc_type = "pBis",
                                dist_prop_min = 0.05, dist_bis_max = 0.00) {
  
  scored_mat <- scored_obj$scored
  anabut <- CTT::itemAnalysis(
    scored_mat,
    NA.Delete = TRUE,
    hardFlag = p_min,
    easyFlag = p_max,
    pBisFlag = disc_min,
    bisFlag = disc_min
  )
  
  # Distractor analysis (for multiple-choice raw data)
  anadis <- tryCatch({
    CTT::distractorAnalysis(scored_obj$raw, scored_obj$key, nGroups = 3)
  }, error = function(e) NULL)
  
  extract_distractors <- function(anadis_list, key_vec) {
    if (is.null(anadis_list)) {
      return(data.frame(Item = colnames(scored_mat), Distractor_Status = "N/A (Dichotomous Input)"))
    }
    res <- lapply(names(anadis_list), function(nm) {
      ele <- anadis_list[[nm]]
      if (is.null(ele)) return(data.frame(Item = nm, Distractor_Status = "No Data"))
      df <- as.data.frame(ele)
      if (!"Option" %in% names(df)) df$Option <- rownames(df)
      
      # Exclude the correct answer key from distractor evaluation
      correct_opt <- toupper(trimws(key_vec[nm]))
      dist_df <- df[toupper(trimws(df$Option)) != correct_opt, , drop = FALSE]
      
      nonfunc <- which(
        is.na(dist_df$PropChosen) |
          dist_df$PropChosen < dist_prop_min |
          (!is.na(dist_df$Biserial) & dist_df$Biserial > dist_bis_max)
      )
      
      status <- if (nrow(dist_df) == 0) {
        "N/A"
      } else if (length(nonfunc) == 0) {
        "Functional"
      } else {
        paste0("Revise (", paste(dist_df$Option[nonfunc], collapse = ", "), ")")
      }
      data.frame(Item = nm, Distractor_Status = status, stringsAsFactors = FALSE)
    })
    dplyr::bind_rows(res)
  }
  
  dist_summary <- extract_distractors(anadis, scored_obj$key)
  
  item_table <- anabut$itemReport %>%
    transmute(
      Item = itemName,
      Difficulty_p = round(itemMean, 3),
      Point_Biserial = round(pBis, 3),
      Biserial = round(bis, 3),
      Alpha_If_Deleted = round(alphaIfDeleted, 3)
    ) %>%
    left_join(dist_summary, by = "Item") %>%
    mutate(
      Disc_Index = if (disc_type == "pBis") Point_Biserial else Biserial,
      Difficulty_Level = case_when(
        Difficulty_p > p_max ~ "Easy",
        Difficulty_p >= p_min ~ "Moderate",
        TRUE ~ "Difficult"
      ),
      Discrimination_Status = ifelse(Disc_Index >= disc_min, "Acceptable", "Low"),
      Decision = case_when(
        Disc_Index < disc_min ~ "Reject / Major Revision",
        Difficulty_p < p_min | Difficulty_p > p_max ~ "Revise Difficulty",
        grepl("^Revise", Distractor_Status) ~ "Accept with Distractor Revision",
        TRUE ~ "Accept"
      )
    ) %>%
    select(-Disc_Index)
  
  list(
    item_table = item_table,
    raw_anabut = anabut,
    raw_anadis = anadis
  )
}

# ------------------------------------------------------------------------------
# 3. Reliability, Conditional SEM, Spearman-Brown & Attenuation Correction
# ------------------------------------------------------------------------------
compute_reliability_suite <- function(scored_obj) {
  scores <- scored_obj$scores
  mat <- scored_obj$scored
  k <- ncol(mat)
  n <- nrow(mat)
  
  # Cronbach's Alpha
  item_vars <- apply(mat, 2, var, na.rm = TRUE)
  total_var <- var(scores, na.rm = TRUE)
  alpha_val <- (k / (k - 1)) * (1 - sum(item_vars) / total_var)
  
  # McDonald's Omega Total (safe fallback to Alpha if singular)
  omega_val <- tryCatch({
    om <- suppressWarnings(suppressMessages(psych::omega(mat, nfactors = 1, plot = FALSE)))
    as.numeric(om$omega.tot)
  }, error = function(e) NA_real_)
  
  sd_total <- sd(scores, na.rm = TRUE)
  mean_total <- mean(scores, na.rm = TRUE)
  sem_global <- sd_total * sqrt(max(0, 1 - alpha_val))
  ci95_margin <- 1.96 * sem_global
  
  # Conditional SEM (Lord's binomial error approximation across score levels)
  score_grid <- 0:k
  csem_df <- data.frame(
    Raw_Score = score_grid,
    Proportion_Score = round(score_grid / k, 3),
    Conditional_SEM = round(sqrt((score_grid * (k - score_grid)) / max(1, k - 1)), 3)
  )
  
  list(
    n_examinees = n,
    n_items = k,
    mean_score = round(mean_total, 2),
    sd_score = round(sd_total, 2),
    cronbach_alpha = round(alpha_val, 3),
    mcdonald_omega = round(omega_val, 3),
    sem_global = round(sem_global, 2),
    ci95_margin = round(ci95_margin, 2),
    csem_table = csem_df
  )
}

# Spearman-Brown Prophecy Simulator
simulate_spearman_brown <- function(current_alpha, current_k, target_k_seq) {
  ratios <- target_k_seq / current_k
  predicted_alpha <- (ratios * current_alpha) / (1 + (ratios - 1) * current_alpha)
  data.frame(
    Target_Items = target_k_seq,
    Length_Ratio = round(ratios, 2),
    Predicted_Alpha = round(pmin(0.999, pmax(0, predicted_alpha)), 3)
  )
}

# Correction for Attenuation (Classical True-Score Correlation)
compute_attenuation_correction <- function(r_xy, r_xx, r_yy, n_sample = 151) {
  r_true <- r_xy / sqrt(r_xx * r_yy)
  r_true_capped <- min(1.0, max(-1.0, r_true))
  
  # Approximate standard error & 95% CI via Fisher's z on observed r_xy scaled by attenuation factor
  attenuation_factor <- 1 / sqrt(r_xx * r_yy)
  z_obs <- atanh(max(-0.999, min(0.999, r_xy)))
  se_z <- 1 / sqrt(max(4, n_sample - 3))
  ci_obs_low <- tanh(z_obs - 1.96 * se_z)
  ci_obs_high <- tanh(z_obs + 1.96 * se_z)
  
  data.frame(
    Observed_r = round(r_xy, 3),
    Reliability_X = round(r_xx, 3),
    Reliability_Y = round(r_yy, 3),
    Attenuation_Factor = round(attenuation_factor, 3),
    Disattenuated_r = round(r_true, 3),
    Disattenuated_r_Bounded = round(r_true_capped, 3),
    CI95_Lower = round(max(-1, ci_obs_low * attenuation_factor), 3),
    CI95_Upper = round(min(1, ci_obs_high * attenuation_factor), 3)
  )
}

# ------------------------------------------------------------------------------
# 4. CTT Test Equating & Method Comparison Engine
# ------------------------------------------------------------------------------
generate_equating_demo <- function(scored_obj, seed = 2026) {
  set.seed(seed)
  mat_x <- scored_obj$scored
  k <- ncol(mat_x)
  n_x <- nrow(mat_x)
  p_vals <- colMeans(mat_x)
  
  # Generate Form Y (n = 160, slightly lower ability shift & slightly harder non-anchor items)
  n_y <- 160
  theta_x <- scale(rowSums(mat_x))[, 1]
  theta_y <- rnorm(n_y, mean = -0.35, sd = 1.05)
  
  # Items 1..10 are common anchor items; items 11..k are unique to Form Y
  p_y <- p_vals
  p_y[11:k] <- pmin(0.92, pmax(0.12, p_vals[11:k] - runif(k - 10, 0.03, 0.12)))
  
  mat_y <- sapply(seq_len(k), function(j) {
    logit_p <- qlogis(pmin(0.95, pmax(0.05, p_y[j])))
    prob <- plogis(logit_p + 0.85 * theta_y)
    rbinom(n_y, 1, prob)
  })
  colnames(mat_y) <- colnames(mat_x)
  
  list(
    form_x = as.data.frame(mat_x),
    form_y = as.data.frame(mat_y),
    anchor_cols = 1:min(10, floor(k / 3))
  )
}

compare_equating_methods <- function(form_x_mat, form_y_mat, design = "EG", anchor_cols = 1:10) {
  k_x <- ncol(form_x_mat)
  k_y <- ncol(form_y_mat)
  
  if (design == "NEAT") {
    rx <- equate::freqtab(cbind(total = rowSums(form_x_mat), anchor = rowSums(form_x_mat[, anchor_cols, drop = FALSE])),
                          scales = list(0:k_x, 0:length(anchor_cols)))
    ry <- equate::freqtab(cbind(total = rowSums(form_y_mat), anchor = rowSums(form_y_mat[, anchor_cols, drop = FALSE])),
                          scales = list(0:k_y, 0:length(anchor_cols)))
    
    eq_mean <- equate::equate(rx, ry, type = "mean", method = "chained")
    eq_lin  <- equate::equate(rx, ry, type = "linear", method = "chained")
    eq_eqp  <- equate::equate(rx, ry, type = "equipercentile", method = "chained", smooth = "loglinear")
  } else {
    rx <- equate::freqtab(rowSums(form_x_mat), scales = 0:k_x)
    ry <- equate::freqtab(rowSums(form_y_mat), scales = 0:k_y)
    
    eq_mean <- equate::equate(rx, ry, type = "mean")
    eq_lin  <- equate::equate(rx, ry, type = "linear")
    eq_eqp  <- equate::equate(rx, ry, type = "equipercentile", smooth = "loglinear")
  }
  
  # Ekstraksi vektor numerik secara aman (kompatibel lintas versi paket equate)
  get_se <- function(eq_obj, n_len) {
    if (!is.null(eq_obj$concordance$se)) {
      as.numeric(eq_obj$concordance$se)
    } else if (!is.null(eq_obj$se)) {
      as.numeric(eq_obj$se)
    } else {
      rep(NA_real_, n_len)
    }
  }
  
  raw_x <- 0:k_x
  yx_mean <- as.numeric(eq_mean$concordance$yx)
  yx_lin  <- as.numeric(eq_lin$concordance$yx)
  yx_eqp  <- as.numeric(eq_eqp$concordance$yx)
  
  se_mean <- get_se(eq_mean, length(raw_x))
  se_lin  <- get_se(eq_lin, length(raw_x))
  se_eqp  <- get_se(eq_eqp, length(raw_x))
  
  
  conv_df <- data.frame(
    Form_X_Raw = raw_x,
    Identity = raw_x,
    Mean_Equated = round(yx_mean, 2),
    Linear_Equated = round(yx_lin, 2),
    Equipercentile_Equated = round(yx_eqp, 2),
    SEE_Mean = round(se_mean, 3),
    SEE_Linear = round(se_lin, 3),
    SEE_Equipercentile = round(se_eqp, 3)
  )
  
  # Weighted RMSD relative to Identity & Mean SEE
  freq_x <- as.numeric(table(factor(rowSums(form_x_mat), levels = raw_x)))
  weights <- freq_x / sum(freq_x)
  rmsd <- function(est) sqrt(sum(weights * (est - raw_x)^2, na.rm = TRUE))
  
  summary_df <- data.frame(
    Method = c("Identity (No Equating)", "Mean Equating", "Linear Equating", "Equipercentile (Log-Linear)"),
    Design = design,
    Mean_SEE = round(c(0, mean(se_mean, na.rm = TRUE), mean(se_lin, na.rm = TRUE), mean(se_eqp, na.rm = TRUE)), 3),
    Max_SEE = round(c(0, max(se_mean, na.rm = TRUE), max(se_lin, na.rm = TRUE), max(se_eqp, na.rm = TRUE)), 3),
    Weighted_RMSD = round(c(0, rmsd(yx_mean), rmsd(yx_lin), rmsd(yx_eqp)), 3)
  )
  
  list(
    concordance = conv_df,
    comparison = summary_df
  )
}


# ------------------------------------------------------------------------------
# 5. Automated Diagnostic Interpretation & Individual Score Reporting
# ------------------------------------------------------------------------------
generate_diagnostic_narrative <- function(calib_obj, rel_obj) {
  tbl <- calib_obj$item_table
  n_tot <- nrow(tbl)
  n_acc <- sum(tbl$Decision == "Accept")
  n_dist <- sum(tbl$Decision == "Accept with Distractor Revision")
  n_diff <- sum(tbl$Decision == "Revise Difficulty")
  n_rej <- sum(tbl$Decision == "Reject / Major Revision")
  
  rel_interp <- if (rel_obj$cronbach_alpha >= 0.85) {
    "High internal consistency suitable for individual-level diagnostic and high-stakes decisions."
  } else if (rel_obj$cronbach_alpha >= 0.70) {
    "Acceptable internal consistency suitable for group-level evaluation and classroom screening; caution is advised for high-stakes individual decisions."
  } else {
    "Low internal consistency (< 0.70). Test lengthening or removal of poorly discriminating items is strongly recommended."
  }
  
  reject_items <- tbl$Item[tbl$Decision == "Reject / Major Revision"]
  reject_str <- if (length(reject_items) > 0) paste(reject_items, collapse = ", ") else "None"
  
  list(
    reliability_statement = rel_interp,
    summary_counts = data.frame(
      Category = c("Accept (Ready for Operational Bank)",
                   "Accept with Distractor Revision",
                   "Revise Difficulty (Too Easy/Hard)",
                   "Reject / Major Revision (Low Discrimination)"),
      Count = c(n_acc, n_dist, n_diff, n_rej),
      Percentage = round(c(n_acc, n_dist, n_diff, n_rej) / n_tot * 100, 1)
    ),
    flagged_items_text = reject_str
  )
}

generate_individual_reports <- function(scored_obj, rel_obj, eq_conv = NULL) {
  scores <- scored_obj$scores
  k <- rel_obj$n_items
  sem <- rel_obj$sem_global
  ci <- rel_obj$ci95_margin
  
  df <- data.frame(
    Examinee_ID = paste0("ID_", sprintf("%03d", seq_along(scores))),
    Raw_Score = scores,
    Percent_Score = round((scores / k) * 100, 1),
    Percentile_Rank = round(rank(scores, ties.method = "average") / length(scores) * 100, 1),
    True_Score_CI95_Low = round(pmax(0, scores - ci), 2),
    True_Score_CI95_High = round(pmin(k, scores + ci), 2)
  )
  
  if (!is.null(eq_conv)) {
    idx <- match(df$Raw_Score, eq_conv$Form_X_Raw)
    df$Equated_Linear <- eq_conv$Linear_Equated[idx]
    df$Equated_Equipercentile <- eq_conv$Equipercentile_Equated[idx]
  }
  
  df <- df %>%
    mutate(
      Proficiency_Band = case_when(
        Percent_Score >= 80 ~ "Mastery (Advanced)",
        Percent_Score >= 60 ~ "Proficient",
        Percent_Score >= 40 ~ "Developing",
        TRUE ~ "Needs Remediation"
      )
    )
  
  df
}