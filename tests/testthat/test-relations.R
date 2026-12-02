for (f in list.files(test_path("..", "..", "R"), pattern = "\\.R$", full.names = TRUE)) source(f)

toy <- tibble::tribble(
  ~individual,   ~female,        ~male,
  "A",           NA,             NA,
  "B",           NA,             NA,
  "C",           NA,             NA,
  "D",           NA,             NA,
  "E",           NA,             NA,
  "AB",          "A",            "B",
  "AB-C",        "AB",           "C",
  "AB-D",        "AB",           "D",
  "AB-C-E",      "AB-C",         "E",
  "Lone",        "E",            "D",
  "Kid",         "AB-C",         "AB-D"
)
ped <- order_pedigree(expand_pedigree(toy))
g <- pedigree_graph(ped)
info <- tibble::tibble(id = ped$id[ped$named], female = NA_character_, male = NA_character_,
                       pi_number = NA_character_, synonyms = NA_character_, comments = NA_character_)

test_that("shared ancestors are found and the meeting point is flagged", {
  sh <- shared_ancestors(ped, c("AB-C", "AB-D"), g)
  expect_setequal(sh$ancestor, c("A", "B", "AB"))
  expect_equal(sh$ancestor[sh$nearest], "AB")
  expect_equal(sh$in_pedigree_of[sh$ancestor == "AB"], "AB-C, AB-D")
  # AB-C = AB x C, so COP(AB-C, AB) = 1/2
  expect_equal(sh[["COP with AB-C"]][sh$ancestor == "AB"], 0.5)
})

test_that("a selected line that is a parent of another counts as shared", {
  sh <- shared_ancestors(ped, c("AB-C", "AB-C-E", "AB-D"), g)
  expect_true("AB-C" %in% sh$ancestor)
  expect_equal(sh$in_pedigree_of[sh$ancestor == "AB-C"], "AB-C, AB-C-E")
  expect_true(sh$nearest[sh$ancestor == "AB-C"])
  # AB is shared by all three and nothing shared by all three sits below it
  expect_true(sh$nearest[sh$ancestor == "AB"])
  expect_false(sh$nearest[sh$ancestor == "A"])
})

test_that("unrelated lines share nothing", {
  expect_equal(nrow(shared_ancestors(ped, c("AB", "Lone"), g)), 0)
  expect_length(shared_membership(ancestry_sets(ped, c("AB", "Lone"), g)), 0)
})

test_that("the combined graph marks selected and shared lines", {
  lines <- c("AB-C", "AB-D")
  sub <- ancestors(ped, lines)
  shared <- shared_membership(ancestry_sets(ped, lines, g))
  net <- pedigree_network(sub, lines, info, collapse = TRUE, shared = shared)
  grp <- setNames(net$nodes$group, net$nodes$id)
  expect_equal(unname(grp[lines]), c("focal", "focal"))
  expect_equal(unname(grp[c("A", "B", "AB")]), rep("shared", 3))
  expect_equal(unname(grp[c("C", "D")]), c("founder", "founder"))
  expect_match(net$nodes$title[net$nodes$id == "AB"], "In the pedigree of:</b> AB-C, AB-D")
})

test_that("shared paths keep only lines below a shared ancestor", {
  lines <- c("AB-C", "AB-D")
  sub <- ancestors(ped, lines)
  keep <- shared_paths(sub, lines, names(shared_membership(ancestry_sets(ped, lines, g))))
  expect_setequal(keep$id[keep$named], c("A", "B", "AB", "AB-C", "AB-D"))
})

test_that("the cross table has a COP column per selected line", {
  lines <- c("AB-C", "AB-D")
  tab <- cross_table(ancestors(ped, lines), ped, info, lines, g)
  expect_equal(tab$line[1:2], lines)
  expect_true(all(c("COP with AB-C", "COP with AB-D", "in_pedigree_of") %in% names(tab)))
  # AB-C and AB-D are half sibs through AB: COP = 1/4
  expect_equal(tab[["COP with AB-D"]][tab$line == "AB-C"], 0.25)
  expect_equal(tab$in_pedigree_of[tab$line == "C"], "AB-C")
})

test_that("descendants of several lines show which they come from", {
  lines <- c("AB-C", "AB-D")
  kin <- setNames(lapply(lines, kinship_with, ped = ped, graph = g), lines)
  d <- descendant_table(ped, lines, g, kin)
  expect_equal(d$line[1], "Kid")
  expect_equal(d$descended_from[d$line == "Kid"], "AB-C, AB-D")
  expect_equal(d$descended_from[d$line == "AB-C-E"], "AB-C")
})

test_that("traits line up side by side", {
  tr <- tibble::tibble(individual = c("AB", "Lone"), pi_number = c("PI1", "PI2"),
                       maturity = c("III", "IV"), height = c(NA, NA))
  out <- trait_comparison(tr, c("Lone", "AB", "Kid"))
  expect_equal(names(out), c("trait", "Lone", "AB"))
  expect_equal(out$trait, "maturity")
  expect_null(trait_comparison(tr, "Kid"))
})

test_that("query strings can list several lines", {
  expect_equal(query_lines("AB-C, AB-D,Nope", ped$id), c("AB-C", "AB-D"))
  expect_equal(query_lines(NULL, ped$id), character())
})

test_that("shared paths work when the generations limit cuts the pedigree", {
  lines <- c("AB-C", "AB-D")
  sub <- ancestors(ped, lines, generations = 1)
  keep <- shared_paths(sub, lines, names(shared_membership(ancestry_sets(ped, lines, g))))
  expect_setequal(keep$id[keep$named], c("AB", "AB-C", "AB-D"))
})
