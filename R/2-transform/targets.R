# =============================================================================
# 2030 targets (same for every country)
# =============================================================================
#
# Source: input/template/TableA1_benchmarks_update_11_25_26.xlsx, sheet
# "Table A1 updated", column "Target value & year to target (updated)".
# Only the targets are used here, never the regional or income benchmarks.
#
# Columns
#   uid    afs_uid of the series the target applies to
#   rule   how the latest value is tested:
#            "below"     value <  target       "at_most"  value <= target
#            "above"     value >  target       "at_least" value >= target
#            "relative"  change against a baseline: not tested (met = NA)
#   value  target value (NA for "relative")
#   text   text printed on the page
#
# Not included: water stress (675), whose target of 25% applies only to the
# countries of the FAO Near East and North Africa region.

TARGETS <- tribble(
  ~uid,  ~rule,      ~value, ~text,
  # Outcome 2. Food security and nutrition
  "128", "below",    2.5,    "2030 target: below 2.5%",                      # undernourishment
  "130", "at_most",  5,      "2030 target: 5% or less",                      # moderate or severe food insecurity
  "131", "at_most",  5,      "2030 target: 5% or less",                      #   men
  "132", "at_most",  5,      "2030 target: 5% or less",                      #   women
  "133", "below",    0.5,    "2030 target: below 0.5%",                      # severe food insecurity
  "134", "below",    0.5,    "2030 target: below 0.5%",                      #   men
  "135", "below",    0.5,    "2030 target: below 0.5%",                      #   women
  "142", "relative", NA,     "2030 target: 40% fewer stunted children",      # stunting (vs baseline)
  "143", "below",    5,      "2030 target: below 5%",                        # wasting
  "144", "below",    5,      "2030 target: below 5%",                        # overweight
  "145", "relative", NA,     "2030 target: 50% less anaemia than in 2012",   # anaemia in women (vs 2012)
  "146", "at_least", 60,     "2030 target: at least 60%",                    # exclusive breastfeeding
  "149", "at_least", 90,     "2030 target: at least 90%",                    # minimum dietary diversity, women
  "636", "above",    99,     "2030 target: above 99%",                       # safely managed drinking water
  # Outcome 3. Protected environment and natural resources. Table A1 writes
  # ">83"; the design (rule R1) counts a value equal to the target as met.
  "680", "at_least", 83,     "2030 target: 83%",                             # terrestrial key biodiversity areas protected
  "679", "at_least", 83,     "2030 target: 83%",                             # freshwater key biodiversity areas protected
  "683", "at_least", 90,     "2030 target: 90%",                             # fish stocks within sustainable levels
  # Outcome 4. Livelihoods, poverty and inequality
  "720", "at_least", 12,     "2030 target: 12 years",                        # mean years of schooling
  "721", "at_least", 12,     "2030 target: 12 years",
  "722", "at_least", 12,     "2030 target: 12 years",
  "733", "at_most",  3,      "2030 target: 3% or less"                       # poverty at USD 3.0 a day
)

#' Target of a series and whether the latest value meets it
#' @param value latest value (NA when only a text such as "<2.5" is published)
#' @param text  that text, used when value is NA: "<2.5" meets "below 2.5"
#' @return NULL if the series has no target; otherwise list(uid, rule,
#'   value, text, met) with met TRUE, FALSE or NA (not testable)
target_check <- function(uid, value = NA_real_, text = NA_character_) {
  t <- TARGETS[TARGETS$uid == uid, ]
  if (nrow(t) == 0) return(NULL)
  met <- NA
  if (t$rule != "relative") {
    if (!is.na(value)) {
      met <- switch(t$rule,
        below    = value <  t$value,
        at_most  = value <= t$value,
        above    = value >  t$value,
        at_least = value >= t$value
      )
    } else if (!is.na(text) && grepl("^\\s*<", text)) {
      # "<2.5": the value is below the bound
      bound <- suppressWarnings(as.numeric(gsub("[<\\s,]", "", text, perl = TRUE)))
      if (!is.na(bound) && t$rule %in% c("below", "at_most")) met <- bound <= t$value
    }
  }
  list(uid = uid, rule = t$rule, value = t$value, text = t$text, met = met)
}

#' Add the 2030 target of `uid` to a block that has data (Outcomes 2 and 3)
#' @param value latest value; text: threshold text such as "<2.5" when value is NA
add_target <- function(b, uid, value, text = NA_character_) {
  if (!b$status %in% c("ok", "partial", "threshold")) return(b)
  t <- target_check(uid, value, text)
  if (is.null(t)) return(b)
  b$values$target <- t
  b$display$target <- t$text
  b$display$target_met <- t$met
  b
}
