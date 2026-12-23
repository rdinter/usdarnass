# nass_set_key(overwrite = TRUE) must only replace NASS_KEY lines in .Renviron

with_fake_home <- function(code) {
  home <- tempfile("home")
  dir.create(home)
  old_home <- Sys.getenv("HOME")
  old_key  <- Sys.getenv("NASS_KEY", unset = NA)
  on.exit({
    Sys.setenv(HOME = old_home)
    if (is.na(old_key)) Sys.unsetenv("NASS_KEY") else Sys.setenv(NASS_KEY = old_key)
    unlink(home, recursive = TRUE)
  })
  Sys.setenv(HOME = home)
  force(code)
}

key1 <- paste(rep("a", 36), collapse = "")
key2 <- paste(rep("b", 36), collapse = "")

test_that("existing .Renviron without NASS_KEY is preserved", {
  with_fake_home({
    renv <- file.path(Sys.getenv("HOME"), ".Renviron")
    writeLines(c("FOO=bar", "R_LIBS_USER=~/R/lib", "# a comment"), renv)
    expect_message(nass_set_key(key1, overwrite = TRUE))
    expect_equal(readLines(renv),
                 c("FOO=bar", "R_LIBS_USER=~/R/lib", "# a comment",
                   paste0("NASS_KEY='", key1, "'")))
    expect_equal(Sys.getenv("NASS_KEY"), key1)
  })
})

test_that("existing NASS_KEY lines are replaced, other lines kept", {
  with_fake_home({
    renv <- file.path(Sys.getenv("HOME"), ".Renviron")
    writeLines(c("FOO=bar", paste0("NASS_KEY='", key1, "'"),
                 "MY_NASS_KEY_NOTE=keep"), renv)
    expect_message(nass_set_key(key2, overwrite = TRUE))
    expect_equal(readLines(renv),
                 c("FOO=bar", "MY_NASS_KEY_NOTE=keep",
                   paste0("NASS_KEY='", key2, "'")))
  })
})

test_that("empty or missing .Renviron gets just the key", {
  with_fake_home({
    renv <- file.path(Sys.getenv("HOME"), ".Renviron")
    expect_message(nass_set_key(key1, overwrite = TRUE))
    expect_equal(readLines(renv), paste0("NASS_KEY='", key1, "'"))
  })
})
