#' @title Derive difficult-to-treat (D2T) RA 0/1 flags, patient-visit level
#' @description Applies the agreed D2T RA definition in MDR-RA. Each patient
#'   is flagged 1/0 (repeated on all of the patient's rows) for:
#'   \itemize{
#'     \item \code{D2T_crit1}: criterion 1 only (see below).
#'     \item \code{D2T_123_any}: criteria 1+2+3, any composite measure.
#'     \item \code{D2T_123_CDAI}, \code{D2T_123_SDAI}, \code{D2T_123_DAS28}:
#'       criteria 1+2+3 using that composite measure only.
#'     \item \code{D2T_12_any}: criteria 1+2, any composite measure.
#'   }
#'   \strong{Criterion 1}: >= 2 modes of action (MOA) of b/tsDMARD, and the
#'   second MOA lasted >= \code{min_moa_months}. Per visit the treatment code
#'   is \code{b<bDMARD>} if bDMARD is non-missing, else \code{ts<tsDMARD>} if
#'   tsDMARD is non-missing (if both are non-missing, bDMARD is used). Missing
#'   treatment is imputed as continuation of the last recorded code; if no
#'   code has been recorded yet it is imputed as bDMARD type 1 (\code{b1}).
#'   Any change of code (b->b, ts->ts, b->ts, ts->b) is a change of MOA. The
#'   FIRST change identifies the second MOA; its duration runs from that visit
#'   to the next change, or to the patient's last visit if there is none.
#'   \strong{Criteria 2+3} are met only if, at the SAME visit, the composite
#'   measure is above its threshold AND at least one of Pat_global, Ph_global
#'   or Pain is >= \code{min_global}. Criterion 2 alone (for \code{D2T_12_any})
#'   needs only the composite measure above threshold at some visit.
#' @param df A data frame (already resolved).
#' @param pat_id_col,visit_col,bdmard_col,tsdmard_col,cdai_col,sdai_col,das28_col,
#'   pat_global_col,ph_global_col,pain_col Column names.
#' @param d2t_col Name of the EXISTING 0/1 D2T variable to verify against the
#'   derived definitions (NULL skips the verification). It is reduced to one
#'   value per patient (1 if the patient ever has D2T == 1, 0 if only 0s, NA if
#'   all missing); patients with both 0 and 1 are counted as \code{n_mixed}.
#' @param cdai_threshold,sdai_threshold,das28_threshold Composite measure is
#'   "above threshold" when strictly greater than these values.
#' @param min_global Minimum (>=) of Pat_global / Ph_global / Pain (0-10).
#' @param min_moa_months Minimum duration of the second MOA, in months.
#' @param require_after_second_moa If TRUE, criteria 2/3 only count at visits
#'   on/after the start of the second MOA (default FALSE: any visit).
#' @param prefix_regex Cohort-code regex (kept for interface consistency).
#' @param nfilter Disclosure floor: non-zero counts below it are returned NA,
#'   and cohorts with fewer than \code{nfilter} patients are omitted.
#' @param newobj Name under which the data frame with the added 0/1 columns
#'   is stored.
#' @details When \code{d2t_col} is given, each patient is classified in the
#'   added column \code{D2T_check} (existing value in \code{D2T_existing}):
#'   \code{ok_1_definition_met} (existing 1, >= 1 definition met),
#'   \code{INCONFORM_1_no_definition_met} (existing 1, none met),
#'   \code{INCONFORM_0_definition_met} (existing 0 but >= 1 definition met),
#'   \code{ok_0_no_definition_met}, \code{existing_NA}. "Definition" = any of
#'   the five derived flags other than \code{D2T_crit1}.
#' @return \code{list(newobj=, n_patients=, counts=, d2t_check=, by_cohort=)}.
#'   \code{d2t_check} (and \code{by_cohort[[co]]$d2t_check}) holds the
#'   categories, the definitions met among existing D2T == 1, the reasons for
#'   non-conformity, and the agreement (both1 / existing1_derived0 /
#'   existing0_derived1 / both0) with each derived definition.
#' @export
derive_d2tDS <- function(df, pat_id_col = "pat_ID",
                         visit_col = "Visit_months_from_diagnosis",
                         bdmard_col = "bDMARD", tsdmard_col = "tsDMARD",
                         cdai_col = "CDAI", sdai_col = "SDAI", das28_col = "DAS28",
                         pat_global_col = "Pat_global", ph_global_col = "Ph_global",
                         pain_col = "Pain", d2t_col = "D2T",
                         cdai_threshold = 50, sdai_threshold = 51,
                         das28_threshold = 3.2, min_global = 5,
                         min_moa_months = 6, require_after_second_moa = FALSE,
                         prefix_regex = "^[A-Za-z]+", nfilter = 5, newobj) {

  for (nm in c(pat_id_col, visit_col, bdmard_col, tsdmard_col, cdai_col,
               sdai_col, das28_col, pat_global_col, ph_global_col, pain_col,
               d2t_col)) {
    if (!nm %in% names(df)) stop("column '", nm, "' not found in data")
  }

  pid_chr <- as.character(df[[pat_id_col]])
  cohort <- ifelse(
    grepl("^[A-Za-z]+", pid_chr),
    sub("^([A-Za-z]+).*", "\\1", pid_chr),
    ifelse(grepl("^[0-9]+$", pid_chr), "Cohort", NA_character_)
  )
  cohort[cohort == ""] <- NA

  def_names <- c("D2T_crit1", "D2T_123_any", "D2T_123_CDAI", "D2T_123_SDAI",
                 "D2T_123_DAS28", "D2T_12_any")

  rows_by_pat <- split(seq_len(nrow(df)), pid_chr)
  pat_ids <- names(rows_by_pat)

  ge  <- function(x, thr) !is.na(x) & x >= thr
  gt  <- function(x, thr) !is.na(x) & x > thr

  flags <- vapply(rows_by_pat, function(idx) {
    out <- setNames(rep(FALSE, length(def_names)), def_names)
    sub <- df[idx, , drop = FALSE]
    sub <- sub[order(sub[[visit_col]], na.last = NA), , drop = FALSE]
    n <- nrow(sub)
    if (n == 0) return(out)
    visits <- sub[[visit_col]]

    # --- treatment code per visit, then imputation ---------------------
    b  <- sub[[bdmard_col]]
    ts <- sub[[tsdmard_col]]
    code <- ifelse(!is.na(b), paste0("b", b),
                   ifelse(!is.na(ts), paste0("ts", ts), NA_character_))
    for (i in seq_len(n)) {
      if (is.na(code[i])) code[i] <- if (i == 1) "b1" else code[i - 1]
    }

    # --- criterion 1 ----------------------------------------------------
    change_idx <- which(code[-1] != code[-n]) + 1
    crit1 <- FALSE
    start2 <- -Inf
    if (length(change_idx) > 0) {
      start2 <- visits[change_idx[1]]
      end2 <- if (length(change_idx) >= 2) visits[change_idx[2]] else max(visits)
      crit1 <- (end2 - start2) >= min_moa_months
    }
    out["D2T_crit1"] <- crit1
    if (!crit1) return(out)

    # --- criteria 2 and 3 (same visit) ----------------------------------
    vis_ok <- if (require_after_second_moa) visits >= start2 else rep(TRUE, n)
    glob <- ge(sub[[pat_global_col]], min_global) |
            ge(sub[[ph_global_col]],  min_global) |
            ge(sub[[pain_col]],       min_global)
    hi_cdai <- gt(sub[[cdai_col]],  cdai_threshold)
    hi_sdai <- gt(sub[[sdai_col]],  sdai_threshold)
    hi_das  <- gt(sub[[das28_col]], das28_threshold)
    hi_any  <- hi_cdai | hi_sdai | hi_das

    out["D2T_123_any"]   <- any(hi_any  & glob & vis_ok)
    out["D2T_123_CDAI"]  <- any(hi_cdai & glob & vis_ok)
    out["D2T_123_SDAI"]  <- any(hi_sdai & glob & vis_ok)
    out["D2T_123_DAS28"] <- any(hi_das  & glob & vis_ok)
    out["D2T_12_any"]    <- any(hi_any  & vis_ok)
    out
  }, logical(length(def_names)))
  flags <- t(flags)                      # patients x definitions
  rownames(flags) <- pat_ids

  # --- broadcast patient-level flags back to rows ------------------------
  df_out <- df
  pos <- match(pid_chr, pat_ids)
  for (nm in def_names) {
    df_out[[nm]] <- as.integer(flags[pos, nm])
  }

  # --- disclosure-controlled summaries -----------------------------------
  sup <- function(x) if (x > 0 && x < nfilter) NA_integer_ else as.integer(x)
  def_only <- def_names[-1]

  # --- verification of the existing D2T variable ---------------------------
  summarise_check <- NULL
  if (!is.null(d2t_col)) {
    ex_info <- t(vapply(rows_by_pat, function(idx) {
      v <- suppressWarnings(as.numeric(as.character(df[[d2t_col]][idx])))
      v <- v[!is.na(v)]
      c(existing = if (length(v) == 0) NA_real_ else as.numeric(any(v == 1)),
        mixed = as.numeric(length(unique(v)) > 1))
    }, numeric(2)))
    ex <- ex_info[, "existing"]
    mixed <- ex_info[, "mixed"] == 1
    one <- !is.na(ex) & ex == 1
    zero <- !is.na(ex) & ex == 0
    any_def <- rowSums(flags[, def_only, drop = FALSE]) > 0
    crit1 <- flags[, "D2T_crit1"]
    check <- ifelse(is.na(ex), "existing_NA",
             ifelse(ex == 1,
                    ifelse(any_def, "ok_1_definition_met", "INCONFORM_1_no_definition_met"),
                    ifelse(any_def, "INCONFORM_0_definition_met", "ok_0_no_definition_met")))
    df_out$D2T_check <- check[pos]
    df_out$D2T_existing <- as.integer(ex[pos])

    summarise_check <- function(i) {
      cats <- c("ok_1_definition_met", "INCONFORM_1_no_definition_met",
                "INCONFORM_0_definition_met", "ok_0_no_definition_met", "existing_NA")
      list(
        categories = setNames(lapply(cats, function(k) sup(sum(i & check == k))), cats),
        n_mixed = sup(sum(i & mixed)),
        existing1_met = c(
          setNames(lapply(def_only, function(nm) sup(sum(i & one & flags[, nm]))),
                   def_only),
          list(any_definition = sup(sum(i & one & any_def)),
               only_12_not_123 = sup(sum(i & one & flags[, "D2T_12_any"] &
                                         !flags[, "D2T_123_any"])))),
        existing1_none_reason = list(
          crit1_not_met = sup(sum(i & one & !any_def & !crit1)),
          crit1_met_crit2_not_met = sup(sum(i & one & !any_def & crit1))),
        agreement = setNames(lapply(def_only, function(nm) {
          d <- flags[, nm]; k <- i & !is.na(ex)
          list(both1 = sup(sum(k & one & d)),
               existing1_derived0 = sup(sum(k & one & !d)),
               existing0_derived1 = sup(sum(k & zero & d)),
               both0 = sup(sum(k & zero & !d)))
        }), def_only))
    }
  }

  counts <- setNames(lapply(def_names, function(nm) sup(sum(flags[, nm]))), def_names)
  d2t_check <- if (is.null(summarise_check)) NULL else
    summarise_check(rep(TRUE, length(pat_ids)))

  cohort_by_pat <- cohort[match(pat_ids, pid_chr)]
  cohorts <- unique(cohort_by_pat[!is.na(cohort_by_pat)])
  by_cohort <- setNames(lapply(cohorts, function(co) {
    idx <- which(cohort_by_pat == co)
    n <- length(idx)
    if (n < nfilter) return(NULL)
    res <- c(list(n_patients = n),
      setNames(lapply(def_names, function(nm) sup(sum(flags[idx, nm]))), def_names))
    if (!is.null(summarise_check)) {
      res$d2t_check <- summarise_check(cohort_by_pat %in% co)
    }
    res
  }), cohorts)
  by_cohort <- Filter(Negate(is.null), by_cohort)

  base::assign(newobj, df_out, envir = parent.frame())
  list(newobj = newobj, n_patients = length(pat_ids),
       counts = counts, d2t_check = d2t_check, by_cohort = by_cohort)
}