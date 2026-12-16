checkManDocumentation <- function(.BiocPackage, libloc) {
    package_dir <- .BiocPackage$sourceDir
    package_name <- .BiocPackage$packageName
    # canned man prompts
    checkForPromptComments(.BiocPackage)

    # non empty value section exists
    checkForValueSection(.BiocPackage)

    # exports are documented and 80% runnable
    checkExportsAreDocumented(.BiocPackage, lib.loc = libloc)

    # usage of donttest and dontrun
    checkUsageOfDont(.BiocPackage)
}

checkForPromptComments <- function(.BiocPackage) {
    manfiles <- .BiocPackage$manSources
    bad <- vapply(
        manfiles,
        function(manpage) {
            lines <- readLines(manpage, warn = FALSE)
            any(grepl("^%%\\s+~", lines))
        },
        logical(1L)
    )

    if (any(bad))
        handleNote(
            "Auto-generated '%% ~' comments found in Rd man pages.",
            messages = names(bad)[bad]
        )
}

.tagListExtract <- function(rd, tags, Tag) {
    if (missing(tags))
        tags <- .RdTags(rd)
    if (!Tag %in% tags)
        character(0L)
    else
        unlist(rd[tags == Tag], recursive = FALSE)
}

.tagsExtract <- function(rd, tags, Tag) {
    tagList <- .tagListExtract(rd = rd, tags = tags, Tag = Tag)
    as.character(tagList)
}

.isInternalRd <- function(rd, tags) {
    if (missing(tags))
        tags <- .RdTags(rd)
    keywords <- trimws(.tagsExtract(rd, tags = tags, Tag = "\\keyword"))
    "internal" %in% keywords
}

.valueInParsedRd <- function(rd, tags) {
    tagList <- .tagListExtract(rd, tags, "\\value")
    values <- Filter(function(x) attr(x, "Rd_tag") != "COMMENT", tagList)
    value <- paste(values, collapse = "")
    nzchar(trimws(value)) && length(values)
}

.parse_Rd_pack <- function(manpage, usesRdpack, encoding = "unknown") {
    sysfile_rdpack <- system.file(package = "Rdpack")
    rdpack_avail <- nzchar(sysfile_rdpack)
    if (usesRdpack && rdpack_avail)
        rdmacros <- file.path(
            sysfile_rdpack, "help", "macros", "refmacros.Rd"
        )
    else
        rdmacros <- file.path(R.home("share"), "Rd", "macros", "system.Rd")

    tools::parse_Rd(manpage, encoding = encoding, macros = rdmacros)
}

.read_all_rds <- function(manpages, usesRdpack, encoding = "unknown") {
    lapply(
        manpages,
        function(manpage, usesRdpack, encoding) {
            .parse_Rd_pack(manpage, usesRdpack, encoding)
        },
        usesRdpack = usesRdpack,
        encoding = encoding
    )
}

.isPackageRd <- function(rd, tags, pkgname) {
    if (missing(tags))
        tags <- .RdTags(rd)
    "package" %in% trimws(docType(rd, tags)) ||
        paste0(pkgname, "-package") %in%
            trimws(.tagsExtract(rd, tags = tags, Tag = "\\alias"))
}

.formatsInParsedRd <- function(rd, tags) {
    formats <- .tagsExtract(rd, tags, "\\format")
    value <- paste(formats, collapse = "")
    nzchar(trimws(value)) && length(formats)
}

.skipRdCheck <- function(rd, tags) TRUE

.whichRdCheck <- function(docType) {
    switch(
        docType,
        internal = ,
        package = ,
        class = .skipRdCheck,
        data = .formatsInParsedRd,
        fun = ,
        .valueInParsedRd
    )
}

checkForValueSection <- function(.BiocPackage) {
    all_rds <- .read_all_rds(
        manpages = .BiocPackage$manSources,
        usesRdpack = .BiocPackage$usesRdpack,
        encoding = .BiocPackage$encoding
    )
    all_tags <- lapply(all_rds, .RdTags)
    docTypes <- mapply(docType, rd = all_rds, tags = all_tags, SIMPLIFY = FALSE)
    hasUsage <- vapply(
        all_tags,
        function(dtag) {
            "\\usage" %in% dtag
        },
        logical(1L)
    )
    isInternal <- vapply(
        seq_along(all_rds),
        function(i) .isInternalRd(all_rds[[i]], tags = all_tags[[i]]),
        logical(1L)
    )
    docTypes[isInternal] <- "internal"
    isData <- docTypes == "data"
    docTypes[!lengths(docTypes) | (hasUsage & !isInternal & !isData)] <- "fun"
    isPackage <- vapply(
        seq_along(all_rds),
        function(i) .isPackageRd(
            all_rds[[i]], tags = all_tags[[i]],
            pkgname = .BiocPackage$packageName
        ),
        logical(1L)
    )
    docTypes[isPackage] <- "package"
    funs <- lapply(docTypes, .whichRdCheck)
    ok <- unlist(Map(
        function(afun, rds, atags) {
            afun(rds, atags)
        },
        afun = funs,
        rds = all_rds,
        atags = all_tags
    ))
    dataOK <- ok[isData]
    elseOK <- ok[!isData]
    if (!all(dataOK)) {
        not_oks <- names(dataOK[!dataOK])
        handleWarningFiles(
            "Empty or missing \\format sections found in data man page(s).",
            messages = not_oks
        )
    }
    if (!all(elseOK)) {
        not_oks <- names(elseOK[!elseOK])
        handleWarningFiles(
            "Empty or missing \\value sections found in man page(s).",
            messages = not_oks
        )
    }
}

# Which pages document things that are exported?
checkExportsAreDocumented <- function(.BiocPackage, lib.loc) {
    pkgdir <- .BiocPackage$sourceDir
    pkgname <- .BiocPackage$packageName
    uses_rd_pack <- .BiocPackage$usesRdpack
    encoding <- .BiocPackage$encoding
    manpages <- .BiocPackage$manSources

    already_loaded <- isNamespaceLoaded(pkgname)
    pkg_ns <- loadNamespace(pkgname, lib.loc = lib.loc)
    exports <- getNamespaceExports(pkg_ns)
    if (!already_loaded)
        try(unloadNamespace(pkg_ns), silent = TRUE)

    badManPages <- character(0)
    exportingPagesCount <- 0L
    noExamplesCount <- 0L

    for (manpage in manpages) {
        rd <- .parse_Rd_pack(
            manpage, usesRdpack = uses_rd_pack, encoding = encoding
        )
        tags <- .RdTags(rd)
        ## internal pages are not user-facing; exclude from the ratio
        if (.isInternalRd(rd, tags))
            next
        name <- .tagsExtract(rd, tags = tags, Tag = "\\name")
        aliases <- .tagsExtract(rd, tags = tags, Tag = "\\alias")
        namesAndAliases <- c(name, aliases)
        exportedTopics <- unique(namesAndAliases[namesAndAliases %in% exports])
        if (length(exportedTopics)) {
            exportingPagesCount <- exportingPagesCount + 1
        }
        if (
            length(exportedTopics) &&
                !doesManPageHaveRunnableExample(rd)
        ) {
            noExamplesCount <- noExamplesCount + 1
            badManPages <- append(badManPages, basename(manpage))
        }
    }

    ratio <- (exportingPagesCount - noExamplesCount) / exportingPagesCount

    if (exportingPagesCount > 0 && ratio < 0.8)
        handleError(
            "At least 80% of man pages documenting exported objects must ",
            "have runnable examples.",
            help_text = "The following pages do not:",
            messages = badManPages
        )
    else if (length(badManPages))
        handleNote(
            "Consider adding runnable examples to man pages that document ",
            "exported objects.",
            messages = badManPages
        )

    badManPages # for testing
}

checkUsageOfDont <- function(.BiocPackage) {
    manpages <- .BiocPackage$manSources

    hasBad <- rep(FALSE, length(manpages))
    hasdontrun <- rep(FALSE, length(manpages))
    uses_rd_pack <- .BiocPackage$usesRdpack
    encoding <- .BiocPackage$encoding
    for (dx in seq_along(manpages)) {
        manpage <- manpages[dx]
        rd <- .parse_Rd_pack(
            manpage, usesRdpack = uses_rd_pack, encoding = encoding
        )
        hasExamples <- "\\examples" %in% .RdTags(rd)
        if (hasExamples) {
            rdCode <- as.character(rd)
            exampleCode <- rdCode[which(rdCode == "\\examples"):length(rdCode)]
            donttest <- "\\donttest" %in% exampleCode
            dontrun <- "\\dontrun" %in% exampleCode
            ## skip pages with the 'internal' keyword
            isInternal <- .isInternalRd(rd)
            if ((donttest || dontrun) && !isInternal)
                hasBad[dx] <- TRUE

            if (dontrun && !isInternal)
                hasdontrun[dx] <- TRUE
        }
    }
    if (any(hasBad)) {
        perVl <- as.character(round(
            length(which(hasBad)) / length(hasBad) * 100
        ))
        handleNoteFiles(
            "Usage of dontrun{} / donttest{} tags found in man page examples. ",
            paste0(perVl, "% of man pages use at least one of these tags."),
            messages = basename(manpages)[hasBad]
        )
    }
    if (any(hasdontrun))
        handleNoteFiles(
            "Use donttest{} instead of dontrun{}.",
            messages = basename(manpages)[hasdontrun]
        )
}
