-- Links a page to its Standard.site record.
-- `sequoia publish` writes `atUri` into each post's front matter; pages without it are left alone.
function Meta(meta)
  if meta.atUri and quarto.doc.is_format("html") then
    quarto.doc.include_text(
      "in-header",
      '<link rel="site.standard.document" href="' .. pandoc.utils.stringify(meta.atUri) .. '">'
    )
  end
end
