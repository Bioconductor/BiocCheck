## source("inst/tinytest/helpers.R")
source("helpers.R")

library(devtools)
library(tinytest)

# checkVersionNumber ------------------------------------------------------
cli::cli_h3("checkVersionNumber")

temp_dir <- tempdir()
.bioctest <- create_test_package(
    test_dir = temp_dir, description = list(Version = "lkjgfhfdlkgjhdflkgj")
)
BiocCheck:::checkVersionNumber(.bioctest)
checkCounter("Garbage version doesn't cause error!")

.bioctest <- create_test_package(
    test_dir = temp_dir, description = list(Version = "1.2.3.4")
)
BiocCheck:::checkVersionNumber(.bioctest)
checkCounter("Version 1.2.3.4 doesn't cause error!")

isDevel <- (BiocManager:::.version_bioc("devel") == BiocManager::version())
testversion <- if (isDevel) "1.2.3" else "1.3.3"
.bioctest <- create_test_package(
    test_dir = temp_dir, description = list(Version = testversion)
)
BiocCheck:::checkVersionNumber(.bioctest)
expect_equivalent(.BiocCheck$getNum("warning"), 1)
.BiocCheck$zero()
unlink(temp_dir, recursive = TRUE)


# checkNewPackageVersionNumber --------------------------------------------
cli::cli_h3("checkNewPackageVersionNumber")

temppkgdir <- tempfile()
.bioctest <- create_test_package(
    test_dir = temppkgdir, description = list(Version = "1.99.3")
)
BiocCheck:::checkNewPackageVersionNumber(.bioctest)
checkCounter(
    "New package x version non-zero",
    "warning"
)

.bioctest <- create_test_package(
    test_dir = temppkgdir, description = list(Version = "0.99.3")
)
BiocCheck:::checkNewPackageVersionNumber(.bioctest)
expect_true(stillZero())

.bioctest <- create_test_package(
    test_dir = temppkgdir, description = list(Version = "0.2.3")
)
BiocCheck:::checkNewPackageVersionNumber(.bioctest)
checkCounter(
    "New package y version not 99",
    "error"
)

.bioctest <- create_test_package(
    test_dir = temppkgdir, description = list(Version = "0.99.1")
)
BiocCheck:::checkNewPackageVersionNumber(.bioctest)
expect_true(stillZero())


# checkRbuildIgnore -------------------------------------------------------
cli::cli_h3("checkRbuildIgnore")

rbuildfile <- file.path(UNIT_TEST_TEMPDIR, ".Rbuildignore")
if (!dir.exists(UNIT_TEST_TEMPDIR))
    dir.create(UNIT_TEST_TEMPDIR, recursive = TRUE)

cat(
    "tests", "tests/", "^tests$", "^tests/", "^tests/$",
    ".*/testthat", "^tests/testthat/cache$", "^longtests/testthat/cache$",
    "longtests", "longtests/", "^longtests/", "^longtests$", "^longtests/$",
    "^nnntests$",
    sep = "\n", file = rbuildfile
)
expect_identical(
    BiocCheck:::.testRbuildignore(readLines(rbuildfile)),
    c(
        TRUE, TRUE, TRUE, TRUE, FALSE,
        FALSE, FALSE, FALSE,
        TRUE, TRUE, TRUE, TRUE, FALSE,
        FALSE
    )
)

# checkBiocCheckOutputFolder ----------------------------------------------
cli::cli_h3("checkBiocCheckOutputFolder")

temp_dir <- tempfile()
.bioctest <- create_test_package(test_dir = temp_dir)
check_folder <- file.path(
    .bioctest$sourceDir, paste0(.bioctest$packageName, ".BiocCheck")
)
dir.create(check_folder, recursive = TRUE)
BiocCheck:::checkBiocCheckOutputFolder(.bioctest)
expect_equivalent(.BiocCheck$getNum("error"), 1L)
.BiocCheck$zero()
unlink(temp_dir, recursive = TRUE)

# checkInstDocFolder ------------------------------------------------------
cli::cli_h3("checkInstDocFolder")

temp_dir <- tempfile()
.bioctest <- create_test_package(test_dir = temp_dir)
inst_dir <- file.path(.bioctest$sourceDir, "inst", "doc")
dir.create(inst_dir, recursive = TRUE)
BiocCheck:::checkInstDocFolder(.bioctest)
expect_equivalent(.BiocCheck$getNum("error"), 0L)

file.create(file.path(inst_dir, "index.html"))
BiocCheck:::checkInstDocFolder(.bioctest)
expect_equivalent(.BiocCheck$getNum("error"), 1L)
.BiocCheck$zero()

unlink(temp_dir, recursive = TRUE)

# checkBiocViews ----------------------------------------------------------
cli::cli_h3("checkBiocViews")

.BiocCheck$zero()
temp_dir <- tempfile()

.bioctest <- create_test_package(
    test_dir = temp_dir, description = list(Foo = "bar")
)
BiocCheck:::checkBiocViews(.bioctest)
checkCounter("missing biocViews doesn't produce error")


.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(biocViews = "foo, Cancer, bar,\n    baz")
)
BiocCheck:::checkBiocViews(.bioctest)
expect_equivalent(
    .BiocCheck$getNum("warning"), 1L,
    info = "invalid biocViews does not produce warning"
)
.BiocCheck$zero()

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(biocViews = "GO, CellBasedAssays")
)
BiocCheck:::checkBiocViews(.bioctest)
expect_equivalent(
    .BiocCheck$getNum("warning"), 0L,
    info = "valid biocViews produce warning"
)
.BiocCheck$zero()

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(biocViews = "aCGH, ChipName")
)
BiocCheck:::checkBiocViews(.bioctest)
expect_equivalent(
    .BiocCheck$getNum("warning"), 1L,
    info = "biocViews from multiple categories don't produce warning"
)
.BiocCheck$zero()
unlink(temp_dir, recursive = TRUE)

# checkBadFiles -----------------------------------------------------------
cli::cli_h3("checkBadFiles")

temp_dir <- tempfile()
.bioctest <- create_test_package(
    test_dir = temp_dir,
    extraActions = function(pkgdir){
        badfile <- file.path(pkgdir, "something.Rproj")
        file.create(badfile)
    }
)
BiocCheck:::checkBadFiles(.bioctest)
## *.Rproj files no longer trigger error
expect_equivalent(0, .BiocCheck$getNum("error"))
.BiocCheck$zero()
unlink(temp_dir, recursive = TRUE)

# checkSystemCalls --------------------------------------------------------
cli::cli_h3("checkSystemCalls")

.bioctest <- read_test_package("testpkg0")
msg <- BiocCheck:::findSymbolsInRFiles(
    .bioctest, "system", "SYMBOL_FUNCTION_CALL"
)
expect_match(msg, "system\\(\\) in R/bad_coding\\.R.*")
.BiocCheck$zero()

# check T / F usage -------------------------------------------------------
cli::cli_h3("check T / F usage")

msg <- BiocCheck:::findSymbolsInRFiles(
    .bioctest, c("T", "F"), "SYMBOL", notLookback = "$"
)
expect_equivalent(
    sum(grepl("R/TFindex.R", msg)), 4L
)
expect_equivalent(
    sum(grepl("R/morecode.R", msg)), 2L
)
.BiocCheck$zero()

# checkLicenseForRestrictiveUse -------------------------------------------
cli::cli_h3("checkLicenseForRestrictiveUse")

BiocCheck:::checkLicenseForRestrictiveUse("GPL-3")
expect_true(stillZero())
.BiocCheck$zero()

BiocCheck:::checkLicenseForRestrictiveUse("GPL (>= 3)")
expect_true(stillZero())
.BiocCheck$zero()

BiocCheck:::checkLicenseForRestrictiveUse("CC BY-NC-ND 4.0")
expect_equivalent(1, .BiocCheck$getNum("error"))
.BiocCheck$zero()

BiocCheck:::checkLicenseForRestrictiveUse("CC BY-NC-ND 4.0 + file LICENSE")
expect_equivalent(1, .BiocCheck$getNum("error"))
.BiocCheck$zero()

BiocCheck:::checkLicenseForRestrictiveUse("UNKNOWN")
expect_equivalent(1, .BiocCheck$getNum("note"))
.BiocCheck$zero()

BiocCheck:::checkLicenseForRestrictiveUse(NA_character_)
expect_equivalent(1, .BiocCheck$getNum("note"))
.BiocCheck$zero()

# analyze_licenses --------------------------------------------------------
cli::cli_h3("analyze_licenses")

licensedb <- gsub(
    "$R_HOME", Sys.getenv("R_HOME"),
    BiocCheck:::.LICENSE_DB_LOCATION, fixed = TRUE
)
result <- tools:::analyze_licenses("GPL-3.0", licensedb)
expect_true(!result$is_verified)
BiocCheck:::checkLicenseForRestrictiveUse("GPL-3.0")
expect_equivalent(1, .BiocCheck$getNum("note"))
.BiocCheck$zero()

result <- tools:::analyze_licenses("GPL-3", licensedb)
expect_true(result$is_verified)
BiocCheck:::checkLicenseForRestrictiveUse("GPL-3")
expect_equivalent(0, .BiocCheck$getNum("note"))
.BiocCheck$zero()

# checkIndivFileSizes -----------------------------------------------------
cli::cli_h3("checkIndivFileSizes")

.findLargeFiles_org <- BiocCheck:::.findLargeFiles
.findLargeFiles <- function(...) {
    c("fileA.rda", "fileB.rds")
}
assignInNamespace('.findLargeFiles', .findLargeFiles, "BiocCheck")

temp_dir <- tempfile()
.bioctest <- create_test_package(test_dir = temp_dir)
BiocCheck:::checkIndivFileSizes(.bioctest)
expect_equivalent(.BiocCheck$getNum("warning"), 1)
.BiocCheck$zero()

BiocCheck:::checkDataFileSizes(.bioctest)
expect_equivalent(.BiocCheck$getNum("warning"), 1)
.BiocCheck$zero()
unlink(temp_dir, recursive = TRUE)
assignInNamespace('.findLargeFiles', .findLargeFiles_org, "BiocCheck")

# checkBBScompatibility ---------------------------------------------------
cli::cli_h3("checkBBScompatibility")

temp_dir <- tempfile()
.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(`Package ` = " foo", License = "GPL-2")
)
BiocCheck:::checkBBScompatibility(.bioctest)
checkCounter("Space in DESCRIPTION field name doesn't cause error")
.BiocCheck$zero()

expect_error({
    create_test_package(
        test_dir = temp_dir,
        extraActions = function(pkgdir) {
            badfile <- file.path(pkgdir, "DESCRIPTION")
            writeLines(c(
                "Package: foo",
                "Version: 0.99.0",
                ## blank line causes error
                "",
                "License: GPL-2",
                "Depends: R (>= 4.0.0)"
            ), badfile)
        }
    )
}, info = "Blank line in DESCRIPTION doesn't cause error")

.bioctest <- read_test_package("testpkg0")
BiocCheck:::checkDescFieldLength(.bioctest)
checkCounter(
    "Description field in the DESCRIPTION file is too concise",
    "warning"
)

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(
        Package = "Foo",
        Description = c(
            "This is a test description field in the Foo package.",
            " The field should contain three sentences; otherwise, ",
            " it triggers a NOTE in the check."
        ),
        License = "GPL-2"
    )
)
BiocCheck:::checkDescFieldLength(.bioctest)
checkCounter(
    "The Description field in the DESCRIPTION is less than two sentences",
    "note"
)

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(Package = "Foo", License = "GPL-2")
)
BiocCheck:::checkBBScompatibility(.bioctest)
checkCounter(
    "Package name which doesn't match dir name does not cause error!"
)

expect_error({
    create_test_package(
        test_dir = temp_dir,
        ## override usethis::create_package Version
        extraActions = function(path) {
            badfile <- file.path(path, "DESCRIPTION")
            writeLines(c(
                "Package: foo",
                "License: GPL-2",
                "Depends: R (>= 4.0.0)"
            ), badfile)
        }
    )
}, info = "Missing Version doesn't cause error!")

.bioctest <- create_test_package(
    test_dir = temp_dir,
    pkgpath = file.path(temp_dir, "Foo"),
    extraActions = function(path) {
        badfile <- file.path(path, "DESCRIPTION")
        writeLines(c(
            "Package: Foo",
            "Version: 0.99.0",
            "Authors@R: 1",
            "License: GPL-2",
            "Depends: R (>= 4.0.0)"
        ), badfile)
    }
)
BiocCheck:::checkBBScompatibility(.bioctest)
checkCounter("Wrong class in Authors@R doesn't cause error!")

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(
        Version = "0.99.0",
        `Authors@R` = c(
            "c(person('Bioconductor', 'Package Maintainer',",
            "email='maintainer@bioconductor.org', role=c('aut')))"
        ),
        License = "GPL-2"
    ),
    use.canned = FALSE
)
BiocCheck:::checkBBScompatibility(.bioctest)
checkCounter("Missing cre role in Authors@R doesn't cause error!")
.BiocCheck$zero()


.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(Version = "0.99.0", License = "GPL-2"),
    use.canned = FALSE
)
.desc <- .bioctest$DESCRIPTION
.bioctest$DESCRIPTION <-
    .desc[, colnames(.desc) != "Authors@R", drop = FALSE]
BiocCheck:::checkBBScompatibility(.bioctest)
checkCounter("Missing Maintainer and Authors@R doesn't cause error!")

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(
        `Authors@R` = "person('Joe', 'Blow', role = c('aut', 'cre'))",
        License = "GPL-2"
    ),
    use.canned = FALSE
)
BiocCheck:::checkBBScompatibility(.bioctest)
expect_true(
    .BiocCheck$getNum("error") > 0L,
    "Missing email in Maintainer doesn't cause error!"
)
.BiocCheck$zero()

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(
        Version = "0.99.0",
        `Authors@R` = c(
            "person('Bioconductor Package Maintainer',",
            "email='maintainer@bioconductor.org', role=c('aut', 'cre'))"
        ),
        License = "GPL-2"
    )
)
BiocCheck:::checkBBScompatibility(.bioctest)
expect_true(
    any(
        grepl(
            pattern = "'Authors@R' or 'Author' and 'Maintainer'",
            .BiocCheck$get("error")[["validMaintainer"]]
        )
    )
)
expect_true(
    any(
        grepl(
            pattern = "adding .* ORCID iD",
            .BiocCheck$get("note")[["checkBBScompatibility"]]
        )
    )
)
.BiocCheck$zero()

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(
        Version = "0.99.0",
        Maintainer = "Joe Blow <joe@blow.com>",
        License = "GPL-2"
    )
)
BiocCheck:::checkBBScompatibility(.bioctest)
expect_true(
    grepl(
        pattern = "Remove Maintainer field",
        .BiocCheck$get("error")[["checkBBScompatibility"]]
    )
)
expect_true(
    grepl(
        pattern = "'Authors@R' over the 'Author' and 'Maintainer'",
        .BiocCheck$get("note")[["validMaintainer"]]
    )
)
.BiocCheck$zero()

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(
        Version = "0.99.0",
        `Authors@R` = c(
            "c(person('Bioconductor Package Maintainer',",
            "email='maintainer@bioconductor.org', role=c('aut', 'cre'),",
            "comment = c(ORCID = '0000-0002-1825-0097')),",
            "person('Joe', 'Blow', email='joe@blow.com', role='cre'))"
        ),
        License = "GPL-2"
    )
)
BiocCheck:::checkBBScompatibility(.bioctest)
## ERROR: More than one maintainer
expect_identical(
    .BiocCheck$getNum(c("error", "warning", "note")),
    c(error = 2L, warning = 0L, note = 0L)
)
.BiocCheck$zero()

.bioctest <- create_test_package(
    test_dir = temp_dir,
    extraActions = function(path) {
        dir.create(file.path(path, "inst"))
        cat(
            paste(
                "citEntry(entry='article', title='test',",
                "author=personList(as.person('Lori Kern')), year=2020,",
                "journal='Loris Best', volume='4', issue='12',",
                "textVersion='Shepherd, Lori (2020) test. ",
                "Loris Best. 4(12)')"
            ),
            file = file.path(path,"inst", "CITATION")
        )
    }
)
BiocCheck:::checkForCitationFile(.bioctest)
expect_equivalent(.BiocCheck$getNum("warning"), 1)
.BiocCheck$zero()

.bioctest <- create_test_package(
    test_dir = temp_dir,
    extraActions = function(path) {
        dir.create(file.path(path, "inst"))
        cat(
            paste(
                "citEntry(entry='', title='test',",
                "author=personList(as.person('Lori Kern')), year=2020,",
                "journal='Loris Best', volume='4', issue='12')"
            ),
            file = file.path(path,"inst", "CITATION")
        )
    }
)
BiocCheck:::checkForCitationFile(.bioctest)
expect_equivalent(.BiocCheck$getNum("warning"), 1)
.BiocCheck$zero()
unlink(temp_dir, recursive = TRUE)

# checkUnitTests ----------------------------------------------------------
cli::cli_h3("checkUnitTests")

BiocCheck:::checkUnitTests(UNIT_TEST_TEMPDIR)
expect_equivalent(.BiocCheck$getNum("note"), 1)
.BiocCheck$zero()

.bioctest <- create_test_package(
    extraActions = function(path) {
        dir.create(file.path(path, "tests"), recursive = TRUE)
        cat("nothing", file = file.path(path, "tests", "foo.R"))
    }
)
BiocCheck:::checkUnitTests(.bioctest$sourceDir)
expect_true(stillZero())
.BiocCheck$zero()

BiocCheck:::checkSkipOnBioc(
    system.file("testpackages", "testpkg0", package="BiocCheck")
)
expect_equivalent(.BiocCheck$getNum("note"), 1)
.BiocCheck$zero()

# check coding practice ---------------------------------------------------
cli::cli_h3("check coding practice")

.bioctest <- read_test_package("testpkg0")
msg_sapply <- BiocCheck:::checkSapply(.bioctest)
expect_equivalent(length(msg_sapply), 1)

msg_seq <- BiocCheck:::check1toN(.bioctest)
expect_equivalent(length(msg_seq), 1)
## 1:10 is not flagged; only 1:n
expect_true(grepl("bad_coding.R (line 139,", msg_seq, fixed = TRUE))

msg_eda <- BiocCheck:::checkExternalData(.bioctest)
expect_equivalent(length(msg_eda), 4)

msg_dl <- BiocCheck:::checkOnAttachLoadCalls(.bioctest)
expect_equivalent(length(msg_dl), 2)

avail_pkgs <- BiocManager::available()
msg_sc <- BiocCheck:::checkSingleColon(.bioctest, avail_pkgs)
testval <- ifelse("BiocCheck" %in% avail_pkgs, 1, 0)
expect_equivalent(length(msg_sc), testval)

.bioctest <- read_test_package("testpkg2")
res <- BiocCheck:::findSymbolsInVignettes(.bioctest, c("T", "F"), "SYMBOL")
expect_equivalent(length(res), 1)

.bioctest <- read_test_package("testpkg0")
dir.create(tempdir <- tempfile())
.bioctest$inst_setup(install_dir = tempdir)
msg_show <- BiocCheck:::checkS4ClassShowMethod(.bioctest)
expect_identical(msg_show, "classB")
unlink(tempdir, recursive = TRUE)

# findPasteInSignaler -----------------------------------------------------
cli::cli_h3("findPasteInSignaler")

rfile <- tempfile()
writeLines(c(
    "message(paste('foo', 'bar'))",
    "message(paste('foo', x))",
    "message(paste(x, collapse = '\t'))",
    "message('foo', paste(x, collapse = 't'))"
), rfile)
expect_true(
    length(BiocCheck:::.findPasteInSignaler(rfile)) == 2L
)

# findSignalerInSignaler --------------------------------------------------
cli::cli_h3("findSignalerInSignaler")

.SIGNALERS_TXT <- c("message", "warning", "stop")
rfile <- tempfile()
writeLines(c(
    "message('warning: see here')",
    "warning('error here')",
    "stop('ErrOR: see here')",
    "stop('message here')"
), rfile)
expect_true(
    length(BiocCheck:::.findSignalerInSignaler(rfile, .SIGNALERS_TXT)) == 4L
)

# .BiocPackage install method ---------------------------------------------
cli::cli_h3(".BiocPackage install method")

.bioctest <- create_test_package()
.bioctest$inst_setup()

liblocation <- .bioctest$installDir
expect_true(dir.exists(liblocation))
expect_true(
    identical(
        readLines(
            file.path(dirname(liblocation), "install.stderr")
        ),
        character(0L)
    )
)
testloadEnv <- try(
    loadNamespace(.bioctest$packageName, lib.loc = liblocation)
)
expect_true(is.environment(testloadEnv))
unloadNamespace(testloadEnv)
.bioctest$installDir |>
    dirname() |>
    unlink(recursive = TRUE)

# packageName -------------------------------------------------------------
cli::cli_h3("packageName")

## test tarball rename
.bioctest <- create_test_package(description = list(Version = "0.99.0"))
oldname <- devtools::build(.bioctest$sourceDir)
newname <- file.path(tempdir(), "test.package_0.99.0.tar.gz")

if (!file.rename(oldname, newname)) {
    file.remove(oldname)
    stop("'file.rename()' failed to rename package",
         "\n  oldname: ", oldname, " newname: ", newname,
         "\n  cmd: ", cmd,
         "\n  result:",
         "\n    ", paste(result, collapse="\n    "),
         "\n")
}
expect_identical(
    .BiocPackage$initialize(newname)[["packageName"]],
    .bioctest$packageName
)
file.remove(newname)

# checkDeprecatedPackages -------------------------------------------------
cli::cli_h3("checkDeprecatedPackages")

temp_dir <- tempfile()

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(Depends = "multicore, unitTestTempDir")
)
BiocCheck:::checkDeprecatedPackages(.bioctest)
checkCounter("Depending on multicore didn't cause error!")
unlink(temp_dir, recursive = TRUE)

## status file downloads that fail do not halt BiocCheck
old_cache <- Sys.getenv("R_USER_CACHE_DIR", NA_character_)
Sys.setenv(R_USER_CACHE_DIR = tempfile())

## not cached and cannot be downloaded: NA instead of an error
expect_identical(
    BiocCheck:::get_status_file_cache("http://127.0.0.1:9/meat-index.dcf"),
    NA_character_
)

## cached, then the refresh fails: the cached copy is used
status_lines <- c("Package: pkgA", "PackageStatus: Deprecated")
status_src <- tempfile(fileext = ".dcf")
writeLines(status_lines, status_src)
status_url <- paste0("file://", status_src)
cached <- BiocCheck:::get_status_file_cache(status_url)
expect_identical(readLines(cached), status_lines)
unlink(status_src)
expect_identical(BiocCheck:::get_status_file_cache(status_url), cached)
expect_identical(readLines(cached), status_lines)

if (is.na(old_cache)) {
    Sys.unsetenv("R_USER_CACHE_DIR")
} else {
    Sys.setenv(R_USER_CACHE_DIR = old_cache)
}

# parseFile ---------------------------------------------------------------
cli::cli_h3("parseFile")

temp_dir <- tempfile()
.bioctest <- create_test_package(
    test_dir = temp_dir,
    extraActions = function(path) {
        testFile <- file.path(path, "R", "testfile.R")
        cat("1 + 1", file = testFile)
    }
)
df <- BiocCheck:::parseFile(.bioctest, .bioctest$RSources)
expect_identical(dim(df), c(6L,9L))
## test that  testpkg0_child.Rmd is read in using `child =` chunk
## in testpkg0.Rmd
.bioctest <- read_test_package("testpkg0")
incl <- BiocCheck:::parseFile(
    .bioctest, .bioctest$VigSources["vignettes/testpkg0.Rmd"]
)
expect_true(all(c("2", "+", "1") %in% incl[, "text"]))
unlink(temp_dir, recursive = TRUE)

## unparseable Rd examples are reported as an error instead of halting
temp_dir <- tempfile()
.bioctest <- create_test_package(
    test_dir = temp_dir,
    extraActions = function(path) {
        dir.create(file.path(path, "man"), showWarnings = FALSE)
        writeLines(c(
            "\\name{broken}", "\\alias{broken}", "\\title{Broken}",
            "\\description{Broken example.}",
            "\\examples{", "f <- function(x,", "  y = 1)", "}"
        ), file.path(path, "man", "broken.Rd"))
    }
)
.BiocCheck$zero()
df <- BiocCheck:::parseFile(.bioctest, .bioctest$manSources)
expect_identical(nrow(df), 0L)
expect_identical(
    names(df),
    names(getParseData(parse(text = "1", keep.source = TRUE)))
)
expect_true(grepl("unexpected end of input", attr(df, "parse_error")))
expect_false(grepl("parseFile.tmp", attr(df, "parse_error"), fixed = TRUE))
expect_true(grepl("extracted examples", attr(df, "parse_error"), fixed = TRUE))
parsedCode <- BiocCheck:::parseFiles(.bioctest)
expect_false(any(grepl("broken.Rd", names(parsedCode), fixed = TRUE)))
errs <- unlist(.BiocCheck$get("error"), use.names = FALSE)
expect_true(any(grepl("man/broken.Rd: broken.Rd:", errs, fixed = TRUE)))
checkCounter("Unparseable Rd example didn't cause error!")
unlink(temp_dir, recursive = TRUE)

## unparseable R files are reported by their own name
temp_dir <- tempfile()
.bioctest <- create_test_package(
    test_dir = temp_dir,
    extraActions = function(path) {
        writeLines("f <- function(x,", file.path(path, "R", "broken.R"))
        writeLines("g <- function() 1", file.path(path, "R", "good.R"))
    }
)
.BiocCheck$zero()
rfile <- grep("broken.R$", .bioctest$RSources, value = TRUE)
df <- BiocCheck:::parseFile(.bioctest, rfile)
expect_identical(nrow(df), 0L)
expect_true(grepl("^broken.R:", attr(df, "parse_error")))
expect_false(grepl("line numbers refer", attr(df, "parse_error"), fixed = TRUE))
parsedCode <- BiocCheck:::parseFiles(.bioctest)
expect_false(any(grepl("broken.R", names(parsedCode), fixed = TRUE)))
expect_true(any(grepl("good.R", names(parsedCode), fixed = TRUE)))
errs <- unlist(.BiocCheck$get("error"), use.names = FALSE)
expect_true(any(grepl("R/broken.R: broken.R:", errs, fixed = TRUE)))
checkCounter("Unparseable R file didn't cause error!")
unlink(temp_dir, recursive = TRUE)

## unparseable vignette code is reported, and vignette checks skip the file
temp_dir <- tempfile()
.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(VignetteBuilder = "knitr", Suggests = "knitr"),
    extraActions = function(path) {
        dir.create(file.path(path, "vignettes"))
        writeLines(c(
            "---", "title: broken", "vignette: >",
            "  %\\VignetteIndexEntry{broken}",
            "  %\\VignetteEngine{knitr::rmarkdown}", "---", "",
            "```{r}", "f <- function(x,", "```"
        ), file.path(path, "vignettes", "broken.Rmd"))
    }
)
.BiocCheck$zero()
df <- BiocCheck:::parseFile(.bioctest, .bioctest$VigSources)
expect_identical(nrow(df), 0L)
expect_true(grepl("tangled R code", attr(df, "parse_error"), fixed = TRUE))
expect_false(grepl("parseFile.tmp", attr(df, "parse_error"), fixed = TRUE))
parsedCode <- BiocCheck:::parseFiles(.bioctest)
expect_false(any(grepl("broken.Rmd", names(parsedCode), fixed = TRUE)))
checkCounter("Unparseable vignette code didn't cause error!")
## checks that parse vignettes on their own skip the broken file
expect_silent(BiocCheck:::checkVigSessionInfo(.bioctest))
expect_silent(BiocCheck:::checkVigEvalAllFalse(.bioctest))
expect_true(stillZero())
unlink(temp_dir, recursive = TRUE)

# checkForBrowser ---------------------------------------------------------
cli::cli_h3("checkForBrowser")

.bioctest <- read_test_package("testpkg0")
parsedCode <- BiocCheck:::parseFiles(.bioctest)
res <- BiocCheck:::findSymbolsInParsedCode(
    parsedCodeList = parsedCode,
    symbolNames = "browser",
    tokenTypes = "SYMBOL_FUNCTION_CALL"
)
expect_equivalent(length(res), 1)
.BiocCheck$zero()

# findSymbolsInRFiles -----------------------------------------------------
cli::cli_h3("findSymbolsInRFiles")

.bioctest <- read_test_package("testpkg0")
msg <- BiocCheck:::findSymbolsInRFiles(
    .bioctest, BiocCheck:::.BAD_INSTALL_CALLS, "SYMBOL_FUNCTION_CALL"
)
expect_match(
    msg, "update\\.packages\\(\\)|install\\(\\)"
)
.BiocCheck$zero()

# checkCatInRCode ---------------------------------------------------------
cli::cli_h3("checkCatInRCode")

.bioctest <- read_test_package("testpkg0")
msg <- BiocCheck:::checkCatInRCode(.bioctest, c("cat", "print"))
expect_equivalent(length(msg), 9)
.BiocCheck$zero()

# checkDepDefInRCode ------------------------------------------------------
cli::cli_h3("checkDepDefInRCode")

.bioctest <- read_test_package("testpkg0")
msg <- BiocCheck:::findSymbolsInRFiles(
    .bioctest, c(".Deprecated", ".Defunct"), "SYMBOL_FUNCTION_CALL"
)
expect_equivalent(length(msg), 2L)
.BiocCheck$zero()

# existing packages get a NOTE
BiocCheck:::checkDeprecatedUsage(.bioctest)
expect_equivalent(.BiocCheck$getNum("note"), 1L)
expect_equivalent(.BiocCheck$getNum("warning"), 0L)
.BiocCheck$zero()

# new packages get a WARNING
BiocCheck:::checkDeprecatedUsage(.bioctest, isNewPackage = TRUE)
expect_equivalent(.BiocCheck$getNum("note"), 0L)
expect_equivalent(.BiocCheck$getNum("warning"), 1L)
.BiocCheck$zero()

# checkEqInAssignment -----------------------------------------------------
cli::cli_h3("checkEqInAssignment")

.bioctest <- read_test_package("testpkg0")
msg <- BiocCheck:::checkEqInAssignment(
    .bioctest, symbol = "=", tokenType = "EQ_ASSIGN"
)
expect_equivalent(length(msg), 3)
.BiocCheck$zero()


# checkVignetteDir for Rhtml ----------------------------------------------
cli::cli_h3("checkVignetteDir for Rhtml")

temp_dir <- tempfile()
.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(
        VignetteBuilder="knitr", Suggests="knitr,rmarkdown"
    ),
    extraActions = function(pkgpath) {
        vigdir <- file.path(pkgpath, "vignettes")
        if (!dir.exists(vigdir))
            dir.create(vigdir, recursive = TRUE)
        file.copy(
            system.file(
                "testfiles", "test.Rhtml",
                package = "BiocCheck", mustWork = TRUE
            ),
            file.path(vigdir, "test.Rhtml")
        )
    }
)
BiocCheck:::checkVignetteDir(.bioctest)
expect_equivalent(
    length(.BiocCheck$get("note")[["checkChunkLabels"]]), 3
)
checkCounter(
    "Rhtml vignette missing chunk labels didn't cause note!",
    "note"
)
.BiocCheck$zero()

# checkVigInstalls --------------------------------------------------------
cli::cli_h3("checkVigInstalls")

.bioctest <- read_test_package("testpkg0")
BiocCheck:::checkVigInstalls(.bioctest)
expect_equivalent(.BiocCheck$getNum("error"), 1)
expect_match(
    .BiocCheck$get("error")[[1L]][1L],
    "Package installation calls"
)
.BiocCheck$zero()

# checkDupChunkLabels -----------------------------------------------------
cli::cli_h3("checkDupChunkLabels")

vigfile <-  system.file(
    "testpackages", "testpkg0", "vignettes", "dupChunks.Rmd",
    package="BiocCheck", mustWork = TRUE
)
BiocCheck:::checkDupChunkLabels(vigfile)
expect_equivalent(
    length(.BiocCheck$get("error")[["checkDupChunkLabels"]]), 3
)
checkCounter("Duplicate chunk labels didn't cause error!")

# checkTFSymbolUsage ------------------------------------------------------
cli::cli_h3("checkTFSymbolUsage")

.bioctest <- read_test_package("testpkg0")
BiocCheck:::checkTFSymbolUsage(.bioctest)
expect_equivalent(.BiocCheck$getNum("warning"), 1)
.BiocCheck$zero()

# checkVigSessionInfo -----------------------------------------------------
cli::cli_h3("checkVigSessionInfo")

.bioctest <- read_test_package("testpkg0")
BiocCheck:::checkVigSessionInfo(.bioctest)
expect_equivalent(.BiocCheck$getNum("note"), 1)
.BiocCheck$zero()

# checkForInstall ---------------------------------------------------------
cli::cli_h3("checkForInstall")

.bioctest <- read_test_package("testpkg0")
parsedCode <- BiocCheck:::parseFiles(.bioctest)
res <- BiocCheck:::findSymbolInParsedCode(
    parsedCode, "testpkg0", "install", "SYMBOL_FUNCTION_CALL"
)
expect_equivalent(res, 2)

# checkVigBiocInst --------------------------------------------------------
cli::cli_h3("checkVigBiocInst")

.bioctest <- read_test_package("testpkg0")
BiocCheck:::checkVigBiocInst(.bioctest)
expect_true(.BiocCheck$getNum("warning") == 1)
.BiocCheck$zero()

# checkClassNEEQLookup ----------------------------------------------------
cli::cli_h3("checkClassNEEQLookup")

temp_dir <- tempfile()
.bioctest <- create_test_package(
    test_dir = temp_dir,
    extraActions = function(path) {
        Rdir <- file.path(path, "R")
        if (!dir.exists(Rdir))
            dir.create(Rdir)
        fl <- tempfile(tmpdir = Rdir, fileext = ".R")
        cat(
            paste(
                ## bad
                "class(a)=='foo'", "class(a)!='foo'",
                "if (is(a) == 'character')", "is( a ) != 'numeric'",
                ## ok
                "is(a, 'List')", "is.numeric(a)",
                sep="\n"),
            "\n", file = fl
        )
    }
)
match <- BiocCheck:::checkClassNEEQLookup(.bioctest)
expect_identical(4L, length(match))
unlink(temp_dir, recursive = TRUE)

# checkDESCRIPTIONFile ----------------------------------------------------
cli::cli_h3("checkDESCRIPTIONFile")

dcf <- matrix("https://example.com", dimnames = list(NULL, "URL"))
BiocCheck:::checkRecDESCfields(dcf)
expect_equivalent(.BiocCheck$getNum("note"), 1)
.BiocCheck$zero()

dcf <- matrix("https://example.com", dimnames = list(NULL, "BugReports"))
BiocCheck:::checkRecDESCfields(dcf)
expect_equivalent(.BiocCheck$getNum("note"), 1)
.BiocCheck$zero()

dcf <- matrix(
    c("https://example.com", "https://example.com"), nrow = 1,
    dimnames = list(NULL, c("BugReports", "URL"))
)
BiocCheck:::checkRecDESCfields(dcf)
expect_equivalent(.BiocCheck$getNum("note"), 0)
.BiocCheck$zero()

dcf <- matrix(
    c("https://example.com", "https://example.com"), nrow = 1,
    dimnames = list(NULL, c("BugReports", "URL"))
)
BiocCheck:::checkBiocDepsDESC(dcf)
expect_equivalent(.BiocCheck$getNum("warning"), 1)
.BiocCheck$zero()

dcf <- matrix(
    "S4Vectors (== 0.99.0)", nrow = 1,
    dimnames = list(NULL, "Depends")
)
BiocCheck:::checkBiocDepsDESC(dcf)
expect_equivalent(.BiocCheck$getNum("warning"), 0)
.BiocCheck$zero()

dcf <- matrix(
    "S4Vectors (== 0.99.0)", nrow = 1,
    dimnames = list(NULL, "Depends")
)
BiocCheck:::checkPinnedDeps(dcf)
expect_equivalent(.BiocCheck$getNum("error"), 1)
.BiocCheck$zero()

# remotesUsage ------------------------------------------------------------
cli::cli_h3("checkRemotesUsage")

.bioctest <- read_test_package("testpkg0")
BiocCheck:::checkRemotesUsage(.BiocPackage = .bioctest)
expect_equivalent(1, BiocCheck:::.BiocCheck$getNum("error"))
expect_true(grepl("Remotes:", BiocCheck:::.BiocCheck$get("error")[1]))
.BiocCheck$zero()
.bioctest <- read_test_package("testpkg1")
BiocCheck:::checkRemotesUsage(.bioctest)
expect_equivalent(0, BiocCheck:::.BiocCheck$getNum("error"))
.BiocCheck$zero()

.basiliskCode <- c(
    "basilisk::setBasiliskCheckVersions(FALSE)",
    "ghEnv <- basilisk::BasiliskEnvironment(",
    "    envname = 'ghEnv', pkgname = 'foo',",
    "    packages = c('python=3.12.10'),",
    "    pip = c('git+https://github.com/pypa/sampleproject.git',",
    "        'pandas @ https://example.org/pandas.whl')",
    ")"
)
.writeBasilisk <- function(pkgdir) {
    dir.create(file.path(pkgdir, "R"), showWarnings = FALSE)
    writeLines(.basiliskCode, file.path(pkgdir, "R", "basilisk.R"))
}
temp_dir <- tempfile()
.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(Imports = "basilisk"),
    extraActions = .writeBasilisk
)
BiocCheck:::checkRemotesUsage(.bioctest)
expect_equivalent(2, BiocCheck:::.BiocCheck$getNum("error"))
.errs <- unlist(BiocCheck:::.BiocCheck$get("error"))
expect_true(any(grepl("setBasiliskCheckVersions", .errs)))
expect_true(any(grepl("version-pinned", .errs)))
.BiocCheck$zero()

## no basilisk dependency, no basilisk checks
.bioctest <- create_test_package(
    test_dir = temp_dir, extraActions = .writeBasilisk
)
BiocCheck:::checkRemotesUsage(.bioctest)
expect_true(stillZero())

## pinned PyPI packages are fine
.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(Imports = "basilisk"),
    extraActions = function(pkgdir) {
        dir.create(file.path(pkgdir, "R"), showWarnings = FALSE)
        writeLines(c(
            "env <- basilisk::BasiliskEnvironment('env', 'foo',",
            "    packages = c('python=3.12.10', 'pandas==2.2.3'))"
        ), file.path(pkgdir, "R", "basilisk.R"))
    }
)
BiocCheck:::checkRemotesUsage(.bioctest)
expect_true(stillZero())
unlink(temp_dir, recursive = TRUE)

# LazyDataUsage -----------------------------------------------------------
cli::cli_h3("LazyDataUsage")

.bioctest <- read_test_package("testpkg0")
BiocCheck:::checkLazyDataUsage(.bioctest)
expect_equivalent(1, BiocCheck:::.BiocCheck$getNum("note"))
.BiocCheck$zero()

# checkForLibraryRequire -------------------------------------------------
cli::cli_h3("checkForLibraryRequire")

.bioctest <- read_test_package("testpkg0")
msg <- BiocCheck:::checkForLibraryRequire(.bioctest)
expect_equivalent(1L, .BiocCheck$getNum("warning"))
expect_equivalent(length(msg), 14L)
.BiocCheck$zero()

# getFunctionLengths ------------------------------------------------------
cli::cli_h3("getFunctionLengths")

file <- system.file(
    "testpackages", "testpkg0", "R", "parseme.R",
    package = "BiocCheck"
)
df <- getParseData(parse(file, keep.source = TRUE))
res <- BiocCheck:::getFunctionLengths(df)
res0 <- tibble::tribble(
    ~length, ~startLine, ~endLine, ~codingLines,
    2L,       1L,         2L,      2L,
    1L,       3L,         3L,      1L,
    1L,       6L,         6L,      1L,
    5L,       9L,        13L,      4L,
    4L,      16L,        19L,      4L,
    6L,      23L,        28L,      3L,
    1L,      31L,        31L,      1L,
    1L,      33L,        33L,      1L,
    6L,      35L,        40L,      2L,
    7L,      44L,        50L,      4L
)
res0 <- apply(res0, 1L, force, simplify = FALSE)
names(res0) <- c(
    "_anonymous_.1", "fa", "f2", "f3", "f4", "_anonymous_.23",
    "f5", "f6", "f7", "f8"
)
expect_identical(res0, res)

# getFunctionLengths2 -----------------------------------------------------
cli::cli_h3("getFunctionLengths2")

## 1 function is greater than 50 lines long
.bioctest <- read_test_package("testpkg0")
parsedCode <- BiocCheck:::parseFiles(.bioctest)
res <- BiocCheck:::checkFunctionLengths(parsedCode, "testpkg0")
expect_equivalent(BiocCheck:::.BiocCheck$getNum("note"), 1)
expect_true(
    grepl(
        pattern = "There is 1 function greater than 50 lines",
        x = BiocCheck:::.BiocCheck$note$checkFunctionLengths[[1]]
    ),
    info = "Checking we report functions > 50 lines long."
)
.BiocCheck$zero()

# checkExportsAreDocumented ------------------------------------------------
cli::cli_h3("checkExportsAreDocumented")

.bioctest <- read_test_package("testpkg0")
instdir <- .bioctest$inst_setup()
res <- BiocCheck:::checkExportsAreDocumented(
    .bioctest, lib.loc = instdir
)
expect_equivalent(1, .BiocCheck$getNum("error"))
.BiocCheck$zero()
res <- BiocCheck:::checkUsageOfDont(.bioctest)
expect_equivalent(2, .BiocCheck$getNum("note"))
.BiocCheck$zero()

# checkNEWS ---------------------------------------------------------------
cli::cli_h3("checkNEWS")

BiocCheck:::checkNEWS(system.file("testpackages", "testpkg0",
    package="BiocCheck"))
expect_equivalent(1, .BiocCheck$getNum("note"))
.BiocCheck$zero()
if (!dir.exists(UNIT_TEST_TEMPDIR))
    dir.create(UNIT_TEST_TEMPDIR)
cat("lalala", file = file.path(UNIT_TEST_TEMPDIR, "NEWS"))
BiocCheck:::checkNEWS(UNIT_TEST_TEMPDIR)
expect_true(stillZero())
unlink(file.path(UNIT_TEST_TEMPDIR, "NEWS"))
dir.create(file.path(UNIT_TEST_TEMPDIR, "inst"), FALSE)
cat("lalala", file = file.path(UNIT_TEST_TEMPDIR, "inst", "NEWS.Rd"))
BiocCheck:::checkNEWS(UNIT_TEST_TEMPDIR)
expect_equivalent(1, .BiocCheck$getNum("warning"))
.BiocCheck$zero()
cat("lalala", file = file.path(UNIT_TEST_TEMPDIR, "NEWS.md"))
BiocCheck:::checkNEWS(UNIT_TEST_TEMPDIR)
expect_equivalent(1, .BiocCheck$getNum("note"))
expect_equivalent(1, .BiocCheck$getNum("warning"))
.BiocCheck$zero()
## remove the NEWS files so a rerun in the same session starts clean
unlink(file.path(UNIT_TEST_TEMPDIR, c("NEWS.md", file.path("inst", "NEWS.Rd"))))

## only the files that news() reads count, wherever else 'NEWS' appears
news_dir <- tempfile()
dir.create(file.path(news_dir, "inst"), recursive = TRUE)
dir.create(file.path(news_dir, "vignettes"))
dir.create(file.path(news_dir, "tests", "fixtures"), recursive = TRUE)
cat("lalala", file = file.path(news_dir, "NEWS"))
cat("lalala", file = file.path(news_dir, "vignettes", "NEWS.Rmd"))
cat("lalala", file = file.path(news_dir, "tests", "fixtures", "oldNEWS"))
cat("lalala", file = file.path(news_dir, "inst", "NEWS.txt"))
BiocCheck:::checkNEWS(news_dir)
expect_true(stillZero())
## inst/NEWS.Rd is read before NEWS, so its parse failure is reported
cat("lalala", file = file.path(news_dir, "inst", "NEWS.Rd"))
BiocCheck:::checkNEWS(news_dir)
notes <- unlist(.BiocCheck$get("note"), use.names = FALSE)
warns <- unlist(.BiocCheck$get("warning"), use.names = FALSE)
expect_true(any(grepl("More than one NEWS file", notes, fixed = TRUE)))
expect_identical(sum(c("inst/NEWS.Rd", "NEWS") %in% notes), 2L)
expect_false(any(grepl("NEWS.Rmd|oldNEWS|NEWS.txt", notes)))
expect_identical(length(warns), 1L)
expect_true(grepl("inst/NEWS.Rd", warns, fixed = TRUE))
.BiocCheck$zero()
unlink(news_dir, recursive = TRUE)

# checkFormatting ---------------------------------------------------------
cli::cli_h3("checkFormatting")

.bioctest <- read_test_package("testpkg0")
BiocCheck:::checkFormatting(.bioctest)
expect_equivalent(3, .BiocCheck$getNum("note"))
.BiocCheck$zero()

## roxygen2 indents grouped importFrom() symbols by two spaces
ns_lines <- c(
    "importFrom(BiocIO,",
    "  export,",
    "  import",
    ")"
)
roxy_header <- "# Generated by roxygen2: do not edit by hand"
long_line <- paste0("export(", strrep("a", 80L), ")")
.bioctest <- create_test_package(
    extraActions = function(path) {
        writeLines(
            c(roxy_header, "", ns_lines, long_line),
            file.path(path, "NAMESPACE")
        )
    }
)
BiocCheck:::checkFormatting(.bioctest)
notes <- unlist(.BiocCheck$get("note"), use.names = FALSE)
expect_false(any(grepl("multiples of 4 spaces", notes, fixed = TRUE)))
expect_true(any(grepl("Consider shorter lines", notes, fixed = TRUE)))
.BiocCheck$zero()
## a hand-written NAMESPACE with the same indents still raises the note
.bioctest <- create_test_package(
    extraActions = function(path) {
        writeLines(ns_lines, file.path(path, "NAMESPACE"))
    }
)
BiocCheck:::checkFormatting(.bioctest)
notes <- unlist(.BiocCheck$get("note"), use.names = FALSE)
expect_true(any(grepl(
    "multiples of 4 spaces for line indents; 2 lines", notes, fixed = TRUE
)))
expect_true(any(grepl("NAMESPACE#L2", notes, fixed = TRUE)))
.BiocCheck$zero()

vignette_test_package <- function(vig_lines) {
    create_test_package(
        extraActions = function(path) {
            dir.create(file.path(path, "vignettes"))
            writeLines(vig_lines, file.path(path, "vignettes", "test.Rmd"))
        }
    )
}

## a '---' horizontal rule in the body does not extend the front matter
.bioctest <- vignette_test_package(c(
    "---",
    "title: test",
    "---",
    "",
    "before\tthe rule",
    "",
    "---",
    "",
    "after\tthe rule"
))
BiocCheck:::checkFormatting(.bioctest)
notes <- unlist(.BiocCheck$get("note"), use.names = FALSE)
expect_true(any(grepl("tabs; 2 lines", notes, fixed = TRUE)))
expect_true(any(grepl("vignettes/test.Rmd#L5 before", notes, fixed = TRUE)))
expect_true(any(grepl("vignettes/test.Rmd#L9 after", notes, fixed = TRUE)))
.BiocCheck$zero()

## Markdown text indents are not checked, nor chunks in other languages
.bioctest <- vignette_test_package(c(
    "---",
    "title: test",
    "---",
    "",
    "* a list item whose text",
    "  continues on the next line",
    "1. a numbered item",
    "   continued",
    "",
    "```{python}",
    "if True:",
    "  pass",
    "```",
    "",
    "```{r label, echo=FALSE}",
    "#| fig-cap: a caption",
    "f <- function() {",
    "    1",
    "}",
    "```",
    "",
    "* a list with a chunk",
    "",
    "  ```{r}",
    "  g <- function() {",
    "      2",
    "  }",
    "  ```"
))
BiocCheck:::checkFormatting(.bioctest)
notes <- unlist(.BiocCheck$get("note"), use.names = FALSE)
expect_false(any(grepl("multiples of 4 spaces", notes, fixed = TRUE)))
.BiocCheck$zero()

## R chunk lines with 2-space indents still raise the note
.bioctest <- vignette_test_package(c(
    "---",
    "title: test",
    "---",
    "",
    "* text",
    "  continued",
    "",
    "---",
    "",
    "```{r}",
    "#| echo: false",
    "h <- function() {",
    "  3",
    "}",
    "```",
    "",
    "   ```{R}",
    "   k <- function() {",
    "     4",
    "   }",
    "   ```"
))
BiocCheck:::checkFormatting(.bioctest)
notes <- unlist(.BiocCheck$get("note"), use.names = FALSE)
expect_true(any(grepl(
    "multiples of 4 spaces for line indents; 2 lines", notes, fixed = TRUE
)))
expect_true(any(grepl("vignettes/test.Rmd#L13   3", notes, fixed = TRUE)))
expect_true(any(grepl("vignettes/test.Rmd#L19      4", notes, fixed = TRUE)))
.BiocCheck$zero()

# checkForPromptComments -------------------------------------------------
cli::cli_h3("checkForPromptComments")

.bioctest <- read_test_package("testpkg0")
BiocCheck:::checkForPromptComments(.bioctest)
expect_equivalent(1, .BiocCheck$getNum("note"))
.BiocCheck$zero()

# getPkgType -------------------------------------------------------------
cli::cli_h3("getPkgType")

temp_dir <- tempfile()
.bioctest <- create_test_package(
    test_dir = temp_dir, description = list(Foo = "bar")
)
expect_identical("", .bioctest$packageType)

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(biocViews = "bad, Software")
)
expect_identical(.bioctest$packageType, NA_character_)

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(biocViews = "DifferentialExpression, CellBiology")
)
expect_identical("Software", .bioctest$packageType)

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description =
        list(biocViews = "DifferentialExpression, ChipManufacturer")
)
expect_identical(.bioctest$packageType, NA_character_)

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description =
        list(biocViews = "GeneCardsCustomSchema, ChipManufacturer")
)
expect_identical("AnnotationData", .bioctest$packageType)

# Cancer is not a valid biocView, so return exception
.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(biocViews = "Cancer, HapMap")
)
expect_identical(.bioctest$packageType, NA_character_)

# a valid BiocType overrides the biocViews-derived type
.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(
        biocViews = "DifferentialExpression, CellBiology",
        BiocType = "Workflow"
    )
)
expect_identical("Workflow", .bioctest$packageType)

# an invalid BiocType is ignored in favor of the biocViews-derived type
.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(
        biocViews = "GeneCardsCustomSchema, ChipManufacturer",
        BiocType = "software"
    )
)
expect_identical("AnnotationData", .bioctest$packageType)

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(biocViews = "Cancer, HapMap", BiocType = "Sofware")
)
expect_identical(.bioctest$packageType, NA_character_)
unlink(temp_dir, recursive = TRUE)

# checkForBiocDevelSubscription -------------------------------------------
cli::cli_h3("checkForBiocDevelSubscription")

if (nchar(Sys.getenv("BIOC_DEVEL_PASSWORD"))) {

    temp_dir <- tempfile()
    .bioctest <- create_test_package(
        test_dir = temp_dir,
        description = list(Maintainer = "Joe Blow <foo@bar.com>")
    )
    BiocCheck:::checkForBiocDevelSubscription(.bioctest)
    checkCounter("Maintainer subscribed to the bioc-devel mailing list")

    .bioctest <- create_test_package(
        test_dir = temp_dir,
        description = list(
            Maintainer =
                "Bioconductor Maintainer <maintainer@bioconductor.org>"
        ),
        use.canned = FALSE
    )
    BiocCheck:::checkForBiocDevelSubscription(.bioctest)
    expect_true(stillZero())
    .BiocCheck$zero()

    .bioctest <- create_test_package(
        test_dir = temp_dir,
        description = list(
            Maintainer =
                "Bioconductor Maintainer <MAINTAINER@bioconductor.ORG>"
        ),
        use.canned = FALSE
    )
    BiocCheck:::checkForBiocDevelSubscription(.bioctest)
    expect_true(stillZero())
    .BiocCheck$zero()

    result_email <- BiocCheck:::getMaintainerEmail(.bioctest)
    expect_true(
        identical(result_email, "MAINTAINER@bioconductor.ORG")
    )

    .bioctest <- create_test_package(
        test_dir = temp_dir,
        description = list(
            Package = "uniTestTempDir",
            Version = "0.99.0",
            `Authors@R` = c("person('BioC', 'Maintainer',",
                "email = 'Maintainer@bioconductor.org',",
                "role = c('aut', 'cre'))"
            )
        ),
        use.canned = FALSE
    )
    result_email <- BiocCheck:::getMaintainerEmail(.bioctest)
    expect_identical(result_email, "Maintainer@bioconductor.org")

    .bioctest <- create_test_package(
        test_dir = temp_dir,
        description = list(
            Version = "0.99.0",
            `Authors@R` = c(
                "c(person('Joe', \n  'Blow', email='joe@blow.org',",
                "role=c('aut', 'cre')))"
            )
        ),
        use.canned = FALSE
    )
    BiocCheck:::checkForBiocDevelSubscription(.bioctest)
    checkCounter("Maintainer subscribed to the bioc-devel mailing list")

    .bioctest <- create_test_package(
        test_dir = temp_dir,
        description = list(
            Version = "0.99.0",
            `Authors@R` = c(
                "c(person('BioC', \n  'Maintainer',",
                "email='maintainer@bioconductor.org',",
                "role=c('aut', 'cre')))"
            )
        ),
        use.canned = FALSE
    )
    BiocCheck:::checkForBiocDevelSubscription(.bioctest)
    expect_true(stillZero())
    .BiocCheck$zero()
    unlink(temp_dir, recursive = TRUE)

}

# checkForVersionNumberMismatch -------------------------------------------
cli::cli_h3("checkForVersionNumberMismatch")

temp_dir <- tempfile()
.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(Version="0.0.1")
)
pkgname <- .bioctest$packageName

oldname <- devtools::build(.bioctest$sourceDir)

newname <- file.path(dirname(oldname), paste0(pkgname, "_9.9.9.tar.gz"))
if (!file.rename(oldname, newname)) {
    file.remove(oldname)
    stop("'file.rename()' failed to rename badkpgk",
         "\n  oldname: ", oldname, " newname: ", newname,
         "\n  cmd: ", cmd,
         "\n  result:",
         "\n    ", paste(result, collapse="\n    "),
         "\n")
}
.newbioctest <- .BiocPackage$initialize(newname)

BiocCheck:::checkForVersionNumberMismatch(
    .newbioctest
)
expect_equivalent(.BiocCheck$getNum("error"), 1)
.BiocCheck$zero()
unlink(temp_dir, recursive = TRUE)

# checkForDirectSlotAccess ------------------------------------------------
cli::cli_h3("checkForDirectSlotAccess")

temp_dir <- tempfile()
.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(VignetteBuilder="knitr"),
    extraActions = function(pkgpath) {
        vigdir <- file.path(pkgpath, "vignettes")
        if (!dir.exists(vigdir))
            dir.create(vigdir, recursive = TRUE)
        file.copy(
            system.file(
                "testfiles", "directSlotAccess.Rmd",
                package = "BiocCheck", mustWork = TRUE
            ),
            file.path(vigdir, "directSlotAccess.Rmd")
        )
        file.copy(
            system.file(
                "testfiles", "noDirectSlotAccess.Rmd",
                package = "BiocCheck", mustWork = TRUE
            ),
            file.path(vigdir, "noDirectSlotAccess.Rmd")
        )
    }
)
pkgpath <- .bioctest$sourceDir

parsedCode <- list(
    FooBar = BiocCheck:::parseFile(
        .bioctest, .bioctest$VigSources[1]
    )
)
res <- BiocCheck:::checkForDirectSlotAccess(parsedCode, pkgpath)
expect_equivalent(BiocCheck:::.BiocCheck$getNum("note"), 1)
.BiocCheck$zero()
parsedCode <- list(
    FooBar = BiocCheck:::parseFile(
        .bioctest, .bioctest$VigSources[2]
    )
)
res <- BiocCheck:::checkForDirectSlotAccess(parsedCode, pkgpath)
expect_equivalent(.BiocCheck$getNum("note"), 0)
.BiocCheck$zero()
unlink(temp_dir, recursive = TRUE)

# checkRVersionDependency -------------------------------------------------
cli::cli_h3("checkRVersionDependency")

temp_dir <- tempfile()
.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(Depends = "R (>= 1.0.0)")
)
BiocCheck:::checkRVersionDependency(.bioctest)
expect_equivalent(.BiocCheck$getNum("note"), 1)
.BiocCheck$zero()

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(Depends = "R")
)
BiocCheck:::checkRVersionDependency(.bioctest)
expect_equivalent(.BiocCheck$getNum("note"), 0)
.BiocCheck$zero()

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(Imports = "foobar)")
)
BiocCheck:::checkRVersionDependency(.bioctest)
expect_equivalent(.BiocCheck$getNum("warning"), 0)
.BiocCheck$zero()

.bioctest <- create_test_package(
    test_dir = temp_dir,
    description = list(Depends = "R (>= 10000.0.0)")
)
BiocCheck:::checkRVersionDependency(.bioctest)
expect_equivalent(.BiocCheck$getNum("note"), 0)
.BiocCheck$zero()
unlink(temp_dir, recursive = TRUE)

# doesManPageHaveRunnableExample -------------------------------------------
cli::cli_h3("doesManPageHaveRunnableExample")

good <- tools::parse_Rd(system.file("testpackages", "testpkg0", "man",
        "has-devel.Rd", package = "BiocCheck"))

bad <- tools::parse_Rd(system.file("testpackages", "testpkg0", "man",
        "baddep.Rd", package = "BiocCheck"))

expect_true(BiocCheck:::doesManPageHaveRunnableExample(good))

expect_false(BiocCheck:::doesManPageHaveRunnableExample(bad))

# checkForValueSection ----------------------------------------------------
cli::cli_h3("checkForValueSection")

.bioctest <- read_test_package("testpkg0")
mans <-
    BiocCheck:::.read_all_rds(.bioctest$manSources, .bioctest$usesRdpack)
tags <- lapply(mans, BiocCheck:::.RdTags)
expect_true(!BiocCheck:::.valueInParsedRd(mans[[1]], tags[[1]]))
expect_true(!BiocCheck:::.valueInParsedRd(mans[[2]], tags[[2]]))
expect_true(BiocCheck:::.valueInParsedRd(mans[[3]], tags[[3]]))

.bioctest <- read_test_package("testpkg1")
mans <-
    BiocCheck:::.read_all_rds(.bioctest$manSources, .bioctest$usesRdpack)
tags <- lapply(mans, BiocCheck:::.RdTags)
expect_true(!BiocCheck:::.valueInParsedRd(mans[[1]], tags[[1]]))
expect_true(!BiocCheck:::.valueInParsedRd(mans[[2]], tags[[2]]))

# packageAlreadyExists -----------------------------------------------------
cli::cli_h3("packageAlreadyExists")

## the CRAN index comes from the configured mirror, then cloud.r-project.org
cloud_index <- "https://cloud.r-project.org/src/contrib/PACKAGES"
expect_identical(
    BiocCheck:::.cran_index_urls(c(CRAN = "@CRAN@")), cloud_index
)
expect_identical(
    BiocCheck:::.cran_index_urls(c(CRAN = "https://cran.example.org/")),
    c("https://cran.example.org/src/contrib/PACKAGES", cloud_index)
)
expect_identical(
    BiocCheck:::.cran_index_urls(c(CRAN = "https://cloud.r-project.org")),
    cloud_index
)
expect_identical(BiocCheck:::.cran_index_urls(character(0L)), cloud_index)
expect_identical(BiocCheck:::.cran_index_urls(NULL), cloud_index)
expect_identical(
    BiocCheck:::.cran_index_urls(c(BioCsoft = "https://bioc.example.org")),
    cloud_index
)

## reading a PACKAGES index: the Package field, or NULL when the index is
## missing or lists no packages
index_file <- tempfile("PACKAGES")
writeLines(
    c(
        "Package: pkgA", "Version: 1.0", "Depends: R (>= 4.0)", "",
        "Package: pkgB", "Version: 0.1", ""
    ),
    index_file
)
index_dcf <- BiocCheck:::.read_dcf_url(paste0("file://", index_file))
expect_identical(colnames(index_dcf), "Package")
expect_identical(unname(index_dcf[, "Package"]), c("pkgA", "pkgB"))
expect_null(BiocCheck:::.read_dcf_url(paste0("file://", tempfile())))
writeLines(character(0L), index_file)
expect_null(BiocCheck:::.read_dcf_url(paste0("file://", index_file)))
unlink(index_file)

## a local mirror is read without contacting cloud.r-project.org
local_cran <- tempfile()
dir.create(file.path(local_cran, "src", "contrib"), recursive = TRUE)
writeLines(
    c("Package: LocalOnlyPkg", "Version: 1.0", ""),
    file.path(local_cran, "src", "contrib", "PACKAGES")
)
old_repos <- options(repos = c(CRAN = paste0("file://", local_cran)))
expect_identical(
    unname(BiocCheck:::.read_repo_dcf("CRAN")[, "Package"]), "LocalOnlyPkg"
)
.BiocCheck$zero()
BiocCheck:::checkIsPackageNameAlreadyInUse("localonlypkg", "CRAN")
checkCounter("CRAN name match in a local mirror", "warning")
options(old_repos)
unlink(local_cran, recursive = TRUE)

## offline: Bioconductor VIEWS index in a local file; an index that cannot
## be read is reported as a note, silently, and the next URL is tried
views_file <- tempfile("VIEWS")
writeLines(
    c("Package: LocalBiocPkg", "Version: 1.0", "biocViews: Software", ""),
    views_file
)
views_url <- paste0("file://", views_file)
missing_url <- paste0("file://", tempfile("VIEWS"))
expect_silent(BiocCheck:::.read_repo_dcf("BioCsoft", missing_url))
expect_null(BiocCheck:::.read_repo_dcf("BioCsoft", missing_url))
expect_identical(
    unname(
        BiocCheck:::.read_repo_dcf(
            "BioCsoft", c(missing_url, views_url)
        )[, "Package"]
    ),
    "LocalBiocPkg"
)
.BiocCheck$zero()
BiocCheck:::checkIsPackageNameAlreadyInUse(
    "localbiocpkg", "BioCsoft", index_urls = c(missing_url, views_url)
)
checkCounter("Bioconductor name match in a local VIEWS file", "error")
BiocCheck:::checkIsPackageNameAlreadyInUse(
    "ImNotFound", "BioCsoft", index_urls = views_url
)
expect_true(stillZero())
expect_silent(
    BiocCheck:::checkIsPackageNameAlreadyInUse(
        "LocalBiocPkg", "BioCann", index_urls = missing_url
    )
)
checkCounter("Unreadable package index did not give a note", "note")
unlink(views_file)

## an unreachable repository (offline, HTTP error, hung connection) is tried
## once, with a short timeout, and its checks are skipped so that the tests
## neither fail nor exceed the R CMD check time limit
old_timeout <- options(timeout = 10L)
repo_reachable <- vapply(
    c("CRAN", "BioCsoft", "BioCann", "BioCexp", "BioCworkflows"),
    function(repo) !is.null(BiocCheck:::.read_repo_dcf(repo)),
    logical(1L)
)
expect_name_in_use <- function(pkgName, repo, type = character(0L)) {
    if (!repo_reachable[[repo]])
        return(invisible())
    .BiocCheck$zero()
    BiocCheck:::checkIsPackageNameAlreadyInUse(pkgName, repo)
    conds <- c("note", "warning", "error")
    res <- as.integer(conds %in% type)
    names(res) <- conds
    expect_identical(
        .BiocCheck$getNum(conds), res,
        info = paste0("'", pkgName, "' in ", repo)
    )
}
expect_name_in_use("GenomicRanges", "CRAN")
expect_name_in_use("devtools", "CRAN", "warning")
expect_name_in_use("GenomicRanges", "BioCsoft", "error")
expect_name_in_use("gwascatData", "BioCann", "error")
expect_name_in_use("TENxBrainData", "BioCexp", "error")
expect_name_in_use("annotation", "BioCworkflows", "error")
expect_name_in_use("GenomicRanges", "BioCexp")
expect_name_in_use("GenomicRanges", "BioCann")
expect_name_in_use("GenomicRanges", "BioCworkflows")
for (repo in names(repo_reachable))
    expect_name_in_use("ImNotFound", repo)
options(old_timeout)
.BiocCheck$zero()

# BiocCheckReporters -------------------------------------------------------
cli::cli_h3("BiocCheckReporters")

pkgdir <- system.file("testpackages", package="BiocCheck")
hypo_checkdir <- file.path(pkgdir, "hypoPkg.BiocCheck")
oldCheckDir <- .BiocCheck$metadata$BiocCheckDir
.BiocCheck$metadata$BiocCheckDir <- hypo_checkdir
.BiocCheck$report(debug = FALSE, isOnBBS = TRUE)
expect_true(
    !dir.exists(hypo_checkdir)
)
expect_true(
    !dir.exists(hypo_checkdir)
)
.BiocCheck$metadata$BiocCheckDir <- oldCheckDir

# checkUsageOfDont ---------------------------------------------------------
cli::cli_h3("checkUsageOfDont")

## testpkg0 should trigger this note for 2 out of 3 man pages
.bioctest <- read_test_package("testpkg0")
.bioctest$inst_setup()
notemsg <- capture.output(
    BiocCheck:::checkUsageOfDont(.bioctest), type = "message"
)
expect_equivalent(2, .BiocCheck$getNum("note"))
# here we verify the correct number of pages were detected
expect_true( any(grepl("67%", notemsg)) )
.BiocCheck$zero()

## testpkg1 contains a man page with keyword 'internal'
## this shouldn't trigger the note
.bioctest <- read_test_package("testpkg1")
BiocCheck:::checkUsageOfDont(.bioctest)
expect_equivalent(0, .BiocCheck$getNum("note"))
.BiocCheck$zero()

# checkORCID ---------------------------------------------------------------
cli::cli_h3("checkORCID")

orcid <- c(
    "0000-0001-6197-3471",
    "0000-0001-6197-347X",
    "0000-0001-6197-34XX",
    "0000-0001-6197-3471-0000",
    "",
    NA_character_
)
valid <- c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
expect_identical(valid, BiocCheck:::.checkORCID(orcid))

# getBiocCheckDir <- function() {
.bioctest <- read_test_package("testpkg0")
expect_identical(
    basename(.bioctest$BiocCheckDir), "testpkg0.BiocCheck"
)
expect_identical(
    basename(dirname(.bioctest$BiocCheckDir)),
    "testpackages"
)

# getDirFiles --------------------------------------------------------------
cli::cli_h3("getDirFiles")

vigfiles <- list.files(
    system.file(
        "testpackages", "testpkg0", "vignettes", package="BiocCheck"
    ),
    full.names = TRUE
)
targets <- file.path(basename(dirname(vigfiles)), basename(vigfiles))
expect_identical(
    targets[1], unname(BiocCheck:::.getDirFiles(vigfiles[1]))
)
expect_identical(targets, unname(BiocCheck:::.getDirFiles(vigfiles)))
