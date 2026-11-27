# Column-wide notes must preserve exact payloads and attach one alphabetic marker
# to the specified header, with no obsolete unprefixed note or cell footnote.
expect_jamovi_column_note = function(table, key, text, headers) {
  note = table$notes[[paste0("column_",key)]]
  expect_false(is.null(note),info=key)
  if (is.null(note)) return(invisible(NULL))
  marker = substr(note$note,1L,1L)
  expect_true(marker %in% c("ᵃ","ᵇ","ᶜ","ᵈ","ᵉ","ᶠ","ᵍ","ʰ","ⁱ","ʲ","ᵏ","ˡ","ᵐ","ⁿ","ᵒ","ᵖ"))
  expect_identical(note$note,paste(marker,text))
  expect_null(table$notes[[key]])
  for (name in names(headers)) {
    expect_true(table$getColumn(name)$visible)
    expect_identical(table$getColumn(name)$title,paste0(headers[[name]],marker))
    for (row in seq_len(table$rowCount)) expect_length(table$getCell(name,rowNo=row)$footnotes,0L)
  }
  invisible(note)
}
