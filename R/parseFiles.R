.parseError <- function(infile, outfile, cond) {
    ## keep the first line, dropping the source context and caret
    msg <- strsplit(conditionMessage(cond), "\n", fixed = TRUE)[[1L]][1L]
    ## replace the temporary file path with the source file name
    msg <- gsub(outfile, basename(infile), msg, fixed = TRUE)
    if (grepl("\\.Rd$", infile, TRUE))
        msg <- paste0(msg, " (line numbers refer to the extracted examples)")
    else if (!identical(infile, outfile))
        msg <- paste0(msg, " (line numbers refer to the tangled R code)")
    pd <- .emptyParseData()
    attr(pd, "parse_error") <- msg
    pd
}

## zero-row data frame with the columns of utils::getParseData()
.emptyParseData <- function() {
    data.frame(
        line1 = integer(0L), col1 = integer(0L),
        line2 = integer(0L), col2 = integer(0L),
        id = integer(0L), parent = integer(0L),
        token = character(0L), terminal = logical(0L),
        text = character(0L)
    )
}

parseFile <- function(.BiocPackage, infile) {
    dir.create(parse_dir <- tempfile())
    outfile <- file.path(parse_dir, "parseFile.tmp")
    if (grepl("\\.R$", infile, TRUE))
        outfile <- infile
    if (grepl("\\.Rnw$|\\.Rmd|\\.qmd|\\.Rrst|\\.Rhtml$|\\.Rtex", infile, TRUE))
    {
        vigBuilder <- .BiocPackage$VigBuilder
        if ("knitr" %in% vigBuilder)
            checkInstalled("knitr")
        suppressWarnings(suppressMessages(
            capture.output({
                try_purl_or_tangle(
                    input=infile, output=outfile, quiet = TRUE, documentation=0L
                )
            })
        ))
    } else if (grepl("\\.Rd$", infile, TRUE)) {
        rd <- .parse_Rd_pack(
            infile, usesRdpack = .BiocPackage$usesRdpack,
            encoding = .BiocPackage$encoding
        )
        code <- capture.output(tools::Rd2ex(rd))
        writeLines(code, con=outfile, sep="\n")
    }
    tryCatch({
        p <- parse(outfile, keep.source=TRUE)
        getParseData(p)
    }, error = function(e) .parseError(infile, outfile, e))
}

parseFiles <- function(.BiocPackage)
{
    rfiles <- .BiocPackage$RSources
    manfiles <- .BiocPackage$manSources
    vigfiles <- .BiocPackage$VigSources
    files <- c(rfiles, manfiles, vigfiles)
    parsedCode <- structure(vector("list", length(files)), names = files)
    parseErrors <- character(0L)
    for (file in files)
    {
        df <- parseFile(.BiocPackage, file)
        err <- attr(df, "parse_error")
        if (!is.null(err))
            parseErrors <- c(
                parseErrors, paste0(.getDirFiles(file), ": ", err)
            )
        else if (NROW(df))
            parsedCode[[file]] <- df
    }
    if (length(parseErrors))
        handleErrorFiles(
            "Unable to parse R code; checks that rely on parsing will ",
            "skip these files",
            messages = parseErrors
        )
    Filter(Negate(is.null), parsedCode)
}
