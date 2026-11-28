-- Journal layout for the Research Synthesis Methods submission.
--
-- The journal wants tables in the main document "on separate pages after the
-- reference list, and not incorporated into the main text". This filter
-- numbers the tables in reading order, leaves "[Table N about here]" where
-- each one stood, and appends them after the references, one per page, with
-- a caption. The preprint itself is rendered without it.
--
-- Run after --citeproc so the references are already in place:
--   pandoc preprint.md --citeproc --bibliography=preprint.bib \
--     --lua-filter=journal-tables.lua -o manuscript.docx

local captions = {
  "Status of each part of the evidence: what is held out and what is not.",
  "Arm A: applicability and mean sensitivity of the five detectors across 17 longitudinal meta-analyses.",
  "Rate at which sufficiency_changepoint returns unstable with one discordant study (5 SE) and with none, by number of studies k; 400 replicates per cell (inst/persistence/persistence.R).",
  "Requiring at least r studies on each side of a split, averaged over k = 20, 30 and 40.",
  "Blind coding of the 120-pair calibration sample by screen stratum, against the French et al. (2005) definition of a changed conclusion.",
  "Arm B, pre-specified primary analysis: 560 version pairs in 483 reviews.",
}

local page_break = pandoc.RawBlock("openxml",
  '<w:p><w:r><w:br w:type="page"/></w:r></w:p>')

function Pandoc(doc)
  local tables = {}
  local blocks = doc.blocks:walk({
    Table = function(t)
      table.insert(tables, t)
      return pandoc.Para({ pandoc.Emph({ pandoc.Str("[Table " .. #tables .. " about here]") }) })
    end,
  })
  if #tables ~= #captions then
    error(string.format("journal-tables.lua: %d tables but %d captions", #tables, #captions))
  end
  for i, t in ipairs(tables) do
    blocks:insert(page_break)
    blocks:insert(pandoc.Para({
      pandoc.Strong({ pandoc.Str("Table " .. i .. ".") }),
      pandoc.Space(),
      pandoc.Str(captions[i]),
    }))
    blocks:insert(t)
  end
  doc.blocks = blocks
  return doc
end
