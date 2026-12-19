
#' TODO:
#' check larger example
#' check Bioc example
#' check local package in tempdir()
#' figure out if calling pak::pkg_deps is allowed on CRAN

test_graph = function() {
  og = getOption("repos")
  options(repos = "https://cloud.r-project.org")

  pak::cache_delete(sha256 = "17f24496d548914fdac2b8ed00c7272f2e191ee32eb6bb8336f9beb6691330e0")
  # Delete if it's in the cache...

  dt_res = suppressMessages({havel:::get_pkg_graph("data.table",
                                                   dep_type = c("depends", "imports", "linkingto"),
                                                   pak_res = NULL,
                                                   info_method = "pak")})

  if (og != "@CRAN@") options("repos" = og)

  dt_edges = dt_res[[2]]

  expect_equal(dt_edges,
               structure(c("data.table", "methods"),
                         dim = 2:1,
                         dimnames = list(
                           NULL, "data.table")))


}

test_graph_ggplot2 = function() {
  og = getOption("repos")

  options(repos = "https://cloud.r-project.org")

  pak::cache_delete(sha256 = "77151025e8a17eaa043b2685421772e4e30a8a592493780f0a4583ca7b5e0ec4")

  gg_res_t = suppressMessages({havel:::get_pkg_graph("ggplot2@4.0.5",
                                 dep_type = c("depends", "imports", "linkingto"),
                                 pak_res = NULL,
                                 info_method = "pak")})

  if (og != "@CRAN@") options("repos" = og)

  gg_dep_df = gg_res_t[[1]] |>
    collapse::gv(vars = c("ref", "direct", "package", "deps")) |>
    collapse::roworderv(neworder = order(gg_res_t[[1]]$ref))

  ex_dep_df = havel::pkg_deps_ex$ggplot2 |>
    collapse::gv(vars = c("ref", "direct", "package", "deps"))

  expect_identical(gg_dep_df,
                   ex_dep_df)


}

test_nonexistent = function() {
  expect_error(suppressMessages({havel:::get_pkg_graph("idontexist",
                                     dep_type = c("depends", "imports", "linkingto"),
                                     pak_res = NULL,
                                     info_method = "pak")}))
}

if (at_home()) {
  test_graph()
  test_graph_ggplot2()
  test_nonexistent()

}
