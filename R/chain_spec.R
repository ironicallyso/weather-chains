# Chain files are hand-written YAML, so validate strictly and name the
# offending link: a typo should fail loudly here, not as an odd result later.

# Allowed direction of a link's effect; "present" means the effect merely occurs.
chain_valid_expects <- c("positive", "negative", "present")
chain_link_fields <- c("id", "claim", "test")

read_chain <- function(path, known_tests = names(wc_test_registry())) {
  raw <- yaml::read_yaml(path)
  params <- wc_params()

  if (!is.character(raw$id) || length(raw$id) != 1L || !nzchar(raw$id)) {
    stop("chain needs a non-empty 'id'", call. = FALSE)
  }
  trigger_type <- raw$trigger$type
  if (is.null(trigger_type)) {
    stop("chain '", raw$id, "' needs trigger$type", call. = FALSE)
  }
  if (length(raw$links) < 1L) {
    stop("chain '", raw$id, "' needs at least one link", call. = FALSE)
  }

  links <- purrr::map(raw$links, validate_chain_link, known_tests = known_tests)
  ids <- purrr::map_chr(links, "id")
  dup <- unique(ids[duplicated(ids)])
  if (length(dup) > 0L) {
    stop("duplicate link id: ", paste0("'", dup, "'", collapse = ", "), call. = FALSE)
  }

  # NA (not NULL) for an open end keeps the field present and typed; it means
  # "through the current season".
  to <- if (is.null(raw$years$to)) NA_integer_ else as.integer(raw$years$to)
  from <- if (is.null(raw$years$from)) params$default_first_year else as.integer(raw$years$from)

  structure(
    list(
      id = raw$id,
      title = raw$title %||% raw$id,
      years = list(from = from, to = to),
      trigger = list(type = trigger_type, params = raw$trigger$params %||% list()),
      links = links
    ),
    class = "wc_chain",
    path = path
  )
}

validate_chain_link <- function(link, known_tests) {
  label <- paste0("link '", link$id %||% "<missing id>", "'")
  missing_fields <- setdiff(chain_link_fields, names(link))
  if (length(missing_fields) > 0L) {
    stop(label, " is missing: ", paste(missing_fields, collapse = ", "), call. = FALSE)
  }
  if (!link$test %in% known_tests) {
    stop(label, ": unknown test '", link$test, "'", call. = FALSE)
  }
  expect <- link$params$expect
  if (is.null(expect) || !expect %in% chain_valid_expects) {
    stop(label, " needs params$expect in {",
         paste(chain_valid_expects, collapse = ", "), "}", call. = FALSE)
  }
  list(id = link$id, claim = link$claim, test = link$test, params = link$params)
}

# Local fallback for R < 4.4, where base `%||%` is absent.
`%||%` <- function(x, y) if (is.null(x)) y else x
