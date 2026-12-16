#' TENxTSV: A class to represent 10x tab separated values files
#'
#' This class is general purpose for reading in tabular data from the 10x
#' Genomics website with the `.tsv` file extension. The class also supports
#' compressed files, i.e., those with the `.tsv.gz` extension.
#'
#' @details Typical `.tsv` files obtained from the 10X website are compressed
#'   and contain information relevant to 'barcodes' and 'features'. Currently,
#'   the code only supports files such as `features.tsv.*` and `barcodes.tsv.*`.
#'
#' @inheritParams TENxMTX-class
#'
#' @return A `TENxTSV` class object; a `tibble` for the import method
#'
#' @aliases NULL TENxTSV-class
#'
#' @exportClass TENxTSV
.TENxTSV <- setClass(Class = "TENxTSV", contains = "TENxFile")

#' @describeIn TENxTSV General import method for `tsv` files from 10x;
#'   using `readr::read_tsv` and returning a `tibble` representation
#'
#' @inheritParams BiocIO::import
#'
#' @importFrom readr read_tsv
#'
#' @export
setMethod("import", "TENxTSV", function(con, format, text, ...) {
    resource <- path(con)
    if (identical(Sys.info()[["sysname"]], "Darwin"))
        readr::local_edition(1)
    df <- readr::read_tsv(
        resource, col_names = FALSE, show_col_types = FALSE, progress = FALSE,
        ...
    )
    fname <- basename(resource)
    if (startsWith(fname, "features.tsv"))
        names(df) <- c("ID", "Symbol", "Type", "Chr", "Start", "End")
    else if (startsWith(fname, "barcodes.tsv"))
        names(df) <- "barcode"
    attr(df, "metadata") <- metadata(con)
    df
})

#' TENxTSV: Represent Tab Separated Value files from 10x
#'
#' The constructor function creates an instance of class `TENxTSV` whose data
#' can be imported with the `import` method. The import method works with
#' tabular data from the 10x Genomics website with the `.tsv` and the compressed
#' `.tsv.gz` file extensions. Typically, `.tsv` and `.tsv.gz` files are
#' automatically imported by wrapper functions that import bundled files.
#'
#' @details Typical `.tsv` and `.tsv.gz` files obtained from the 10X website are
#'   compressed and contain information relevant to 'barcodes' and 'features'.
#'   Currently, the code only supports files such as `features.tsv.*` and
#'   `barcodes.tsv.*`.
#'
#' @seealso `import` in [TENxTSV-class]
#'
#' @inheritParams TENxMTX
#'
#' @return A `TENxTSV` class object
#'
#' @examples
#' fl <- system.file(
#'     "extdata", "pbmc_granulocyte_sorted_3k_ff_bc_ex_matrix.tar.gz",
#'     package = "TENxIO", mustWork = TRUE
#' )
#' td <- tempfile()
#' untar(fl, exdir = td)
#' bc <- list.files(
#'     td, pattern = "barcodes.tsv.gz", recursive = TRUE, full.names = TRUE
#' )
#' tsv <- TENxTSV(bc)
#' import(tsv)
#'
#' @export
TENxTSV <-  function(resource, compressed = FALSE, ...) {
    dots <- list(...)
    ext <- dots[["extension"]]
    if (is.null(ext))
        ext <- .get_ext(resource)
    compr <- identical(ext, "tsv.gz")
    if (!ext %in% c("tsv.gz", "tsv"))
        warning("File extension is not 'tsv'; import may fail", call. = FALSE)
    .TENxTSV(resource = resource, compressed = compr, extension = ext)
}

#' @describeIn TENxTSV-class `metadata` method for `TENxTSV` objects
#'
#' @param x A `TENxTSV` object
#'
#' @exportMethod metadata
setMethod("metadata", "TENxTSV", function(x, ...) {
    sn <- slotNames(x)
    snl <- structure(sn, names = sn)
    metadata <- lapply(snl, getElement, object = x)
    metadata[["resource"]] <- basename(metadata[["resource"]])
    list(TENxTSV = metadata)
})
