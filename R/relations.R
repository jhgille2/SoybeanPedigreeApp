##################################################
## Relationships among several selected lines
##
##   ancestry_sets()      named ancestors of each selected line
##   shared_ancestors()   ancestors found in two or more of them, with
##                        COP to each line and the nearest ones flagged
##   shared_paths()       the part of a view that runs from shared
##                        ancestors down to the selected lines
##   descendant_table()   named lines descended from any selected line
##   trait_comparison()   GRIN traits side by side
##################################################

# Named ancestors of each line in `lines`, each line counted as part of
# its own ancestry (so if one selected line is a parent of another, it
# is shared by both). Returns a named list of id vectors.
ancestry_sets <- function(ped, lines, graph = pedigree_graph(ped)) {
  named <- setNames(ped$named, ped$id)
  sets <- map(lines, function(x) {
    up <- names(igraph::subcomponent(graph, x, mode = "in"))
    up[named[up]]
  })
  setNames(sets, lines)
}

# Which selected lines have each individual in their pedigree, as a
# named character vector "A, B" for individuals shared by 2 or more.
shared_membership <- function(sets) {
  if (length(sets) < 2) return(setNames(character(), character()))
  long <- tibble(line = rep(names(sets), lengths(sets)), id = unlist(sets, use.names = FALSE))
  sh <- long |>
    group_by(id) |>
    filter(n() >= 2) |>
    summarise(lines = paste(line, collapse = ", "), .groups = "drop")
  setNames(sh$lines, sh$id)
}

# Named lines in the pedigree of at least two selected lines.
#   ancestor        the shared line
#   n_lines         how many selected lines have it in their pedigree
#   in_pedigree_of  which ones
#   nearest         TRUE if no more recent shared line, descended from
#                   it, is shared by the same selected lines (i.e. it
#                   is where their pedigrees meet, not a founder further
#                   back behind such a meeting point)
#   COP with <line> one column per selected line
shared_ancestors <- function(ped, lines, graph = pedigree_graph(ped),
                             sets = ancestry_sets(ped, lines, graph)) {
  lines <- unique(lines)
  mem <- shared_membership(sets)
  empty <- tibble(ancestor = character(), n_lines = integer(),
                  in_pedigree_of = character(), nearest = logical())
  if (!length(mem)) return(empty)

  ids <- names(mem)
  member_of <- map(ids, function(a) names(sets)[map_lgl(sets, ~ a %in% .x)])
  names(member_of) <- ids

  # A shared ancestor is "nearest" unless another shared individual
  # below it in the pedigree covers at least the same selected lines.
  nearest <- map_lgl(ids, function(a) {
    below <- intersect(names(igraph::subcomponent(graph, a, mode = "out")), ids)
    below <- setdiff(below, a)
    !any(map_lgl(below, ~ all(member_of[[a]] %in% member_of[[.x]])))
  })

  K <- kinship_matrix(ped, union(lines, ids), graph)
  cop <- round(K[ids, lines, drop = FALSE], 4)
  colnames(cop) <- paste("COP with", lines)

  tibble(
    ancestor       = ids,
    n_lines        = lengths(member_of),
    in_pedigree_of = unname(mem),
    nearest        = nearest
  ) |>
    bind_cols(as_tibble(cop)) |>
    arrange(desc(nearest), desc(n_lines), desc(rowSums(cop)), ancestor)
}

# The rows of a view on the paths from shared ancestors down to the
# selected lines: every individual descended from a shared ancestor
# (inside the view), plus the selected lines themselves.
shared_paths <- function(sub, lines, shared_ids) {
  shared_ids <- intersect(shared_ids, sub$id)
  if (!length(shared_ids)) return(sub[sub$id %in% lines, ])
  # Parents beyond the generations limit are not in `sub`; drop them.
  trimmed <- mutate(sub, parent1 = if_else(parent1 %in% id, parent1, NA_character_),
                         parent2 = if_else(parent2 %in% id, parent2, NA_character_))
  g <- pedigree_graph(trimmed)
  keep <- unique(unlist(map(shared_ids, ~ names(igraph::subcomponent(g, .x, mode = "out")))))
  sub[sub$id %in% union(keep, lines), ]
}

# Named lines descended from any of `lines`, with which selected lines
# they descend from and their COP with each. `kin` is a named list of
# kinship_with() results, one per line.
descendant_table <- function(ped, lines, graph, kin) {
  named <- setNames(ped$named, ped$id)
  downs <- map(lines, function(x) {
    d <- names(igraph::subcomponent(graph, x, mode = "out"))
    setdiff(d[named[d]], x)
  })
  names(downs) <- lines
  all_down <- unique(unlist(downs, use.names = FALSE))
  if (!length(all_down)) {
    return(tibble(line = character(), descended_from = character(), n_lines = integer()))
  }
  from <- map(all_down, function(x) lines[map_lgl(downs, ~ x %in% .x)])
  out <- tibble(
    line           = all_down,
    descended_from = map_chr(from, paste, collapse = ", "),
    n_lines        = lengths(from)
  )
  for (l in lines) out[[paste("COP with", l)]] <- round(unname(kin[[l]][all_down]), 4)
  arrange(out, desc(n_lines), line)
}

# GRIN traits for several lines: one row per trait, one column per
# line that has an evaluation. NULL if none do.
trait_comparison <- function(traits, lines) {
  tr <- traits[traits$individual %in% lines, ]
  tr <- tr[!duplicated(tr$individual), ]
  if (!nrow(tr)) return(NULL)
  tr <- tr[match(intersect(lines, tr$individual), tr$individual), ]
  vals <- tr[, setdiff(names(tr), c("individual", "pi_number")), drop = FALSE]
  keep <- colSums(!is.na(vals)) > 0
  vals <- vals[, keep, drop = FALSE]
  out <- as_tibble(t(as.matrix(vals)), .name_repair = "minimal")
  names(out) <- tr$individual
  tibble(trait = str_replace_all(names(vals), "_", " ")) |> bind_cols(out)
}

# Parse the ?line= query: one name, or several separated by commas.
query_lines <- function(q, valid) {
  if (is.null(q)) return(character())
  x <- str_squish(str_split(q, ",")[[1]])
  unique(x[x %in% valid])
}
