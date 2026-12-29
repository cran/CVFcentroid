ocai_validate <- function(data, accept_pct = 1, rescale_pct = 5) {
  if (!is.data.frame(data)) stop("data must be a data frame.", call. = FALSE)
  limits <- list(accept_pct, rescale_pct)
  if (!all(vapply(limits, function(x) is.numeric(x) && length(x) == 1L &&
                  is.finite(x), logical(1))) ||
      accept_pct < 0 || rescale_pct < accept_pct || rescale_pct > 10) {
    stop("Thresholds must satisfy 0 <= accept_pct <= rescale_pct <= 10.", call. = FALSE)
  }

  score_groups <- list(NOW = c("An", "Bn", "Cn", "Dn"),
                       PREFERRED = c("Ap", "Bp", "Cp", "Dp"))
  required <- c("ID", unlist(score_groups, use.names = FALSE))
  missing_columns <- setdiff(required, names(data))
  if (length(missing_columns)) {
    stop("Missing columns: ", paste(missing_columns, collapse = ", "), call. = FALSE)
  }

  if (anyNA(data$ID) || any(!nzchar(trimws(as.character(data$ID)))) ||
      anyDuplicated(data$ID)) {
    stop("ID must contain unique, nonmissing respondent identifiers.", call. = FALSE)
  }

  data[required[-1L]] <- lapply(data[required[-1L]], function(column) {
    if (is.numeric(column)) return(column)
    suppressWarnings(as.numeric(sub(",", ".", as.character(column), fixed = TRUE)))
  })
  slack <- 100 * .Machine$double.eps * 4
  usable <- rep(TRUE, nrow(data))
  audit <- vector("list", length(score_groups))
  for (state in names(score_groups)) {
    columns <- score_groups[[state]]
    values <- as.matrix(data[columns])
    finite <- rowSums(!is.finite(values)) == 0L
    valid <- finite & rowSums(values < 0, na.rm = TRUE) == 0L
    total <- rowSums(values)
    deviation <- abs(total - 100)
    status <- rep("invalid_score", nrow(data))
    status[valid] <- "excluded"
    status[valid & deviation <= 10 + slack] <- "review"
    status[valid & deviation <= rescale_pct + slack] <- "rescaled"
    status[valid & deviation <= accept_pct + slack] <- "accepted"
    status[valid & deviation <= slack] <- "exact"
    rescale <- status == "rescaled"
    if (any(rescale)) {
      values[rescale, ] <- sweep(values[rescale, , drop = FALSE], 1, total[rescale], "/") * 100
    }
    data[columns] <- as.data.frame(values)
    usable <- usable & status %in% c("exact", "accepted", "rescaled")
    audit[[state]] <- data.frame(ID = data$ID, State = rep(state, nrow(data)),
                                 Original_total = ifelse(finite, total, NA_real_),
                                 Deviation_pct = ifelse(finite, deviation, NA_real_),
                                 Status = status, stringsAsFactors = FALSE)
  }
  audit <- do.call(rbind, audit)
  audit$Included <- rep(usable, length(score_groups))
  list(data = data[usable, , drop = FALSE], audit = audit)
}
