# =============================================================================
# Links to the AFS Data Platform (sourced by R/2-Transform-country.R)
# =============================================================================
#
# Each block gets
#   uid    the sub-indicators (afs_uid) it is computed from (outcome*_uids)
#   links  one row per indicator (afs_id without its SUB part):
#            uid      first sub-indicator of the indicator in the block
#            themes   "OT01.TH01.ST02.IND002"
#            source   afs_source_code
#            indicator  afs_indicator_name (shown in the annex of the report)
#            label    short label (names in outcome*_uids), NA if none
#            url      page of the indicator for the country on the platform
#
# Example of url:
#   https://data.review.fao.org/agrifood-systems-data/#/explore?area=032&themes=OT01.TH01.ST02.IND002&view=table&from=2015&to=2026

#' afs_uid -> afs_id, themes and source, from cfg_stage_tbl
indicator_table <- function(cfg) {
  cfg |>
    distinct(afs_uid, .keep_all = TRUE) |>
    transmute(
      uid = afs_uid, afs_id, source = afs_source_code, indicator = afs_indicator_name,
      themes = str_replace(afs_id, "^(OT\\d+)(TH\\d+)(ST\\d+)(IND\\d+).*$", "\\1.\\2.\\3.\\4")
    )
}

platform_url <- function(m49, themes, settings) {
  sprintf("%s?area=%s&themes=%s&view=table&from=%d&to=%d",
          settings$url, m49, themes, settings$from, settings$to)
}

#' Links of one block for one country
block_links <- function(uids, indicators, m49, settings) {
  empty <- tibble(uid = character(), themes = character(), source = character(),
                  indicator = character(), label = character(), url = character())
  if (length(uids) == 0) return(empty)
  labels <- names(uids) %||% rep("", length(uids))
  tibble(uid = unname(uids), label = na_if(labels, "")) |>
    inner_join(indicators, by = "uid") |>
    summarise(uid = first(uid), source = first(source), indicator = first(indicator),
              label = first(na.omit(label)), .by = themes) |>
    mutate(url = platform_url(m49, themes, settings)) |>
    select(names(empty))
}

#' Add uid and links to all blocks of one outcome
add_links <- function(blocks, uids, indicators, m49, settings) {
  imap(blocks, function(b, name) {
    u <- uids[[name]] %||% character()
    b$uid   <- unname(u)
    b$links <- block_links(u, indicators, m49, settings)
    b
  })
}
