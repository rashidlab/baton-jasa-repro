
-- 
local kHeightAttr = 'add-textheight'

local text_height_div = function(el)
  for k,v in pairs(el.attr.attributes) do
    if k == kHeightAttr then
      if quarto.doc.is_format("pdf") then
        local heightAdjust = pandoc.utils.stringify(v)
        local endHeight = '-' .. heightAdjust
        if heightAdjust:sub(1,1) == "-" then
          endHeight = heightAdjust:sub(2)
        end

        local rawStart = pandoc.RawBlock("latex", "\\addtolength{\\textheight}{" .. heightAdjust .."}%")
        local rawEnd = pandoc.RawBlock("latex", "\\addtolength{\\textheight}{" .. endHeight .."}%")
        table.insert(el.content, 1, rawStart)
        table.insert(el.content, rawEnd)

        return el
      end
    end
  end
end

local processSupplementary = function(el) 
  if el.attr.classes:includes('supplementary') then

    if quarto.doc.is_format("pdf") then
      local content = el.content
      local titleText = pandoc.utils.stringify(content);
      titleText = pandoc.text.upper(titleText);
      local rendered = {
        pandoc.RawInline("latex", "\\bigskip\n"),
        pandoc.RawInline("latex", "\\begin{center}\n"),
        pandoc.RawInline("latex", "{\\large\\bf " .. titleText .. "}\n"),
        pandoc.RawInline("latex", "\\end{center}"),
      }
      return pandoc.Div(rendered, el.attr)
    elseif quarto.doc.is_format("html") then
      local content = el.content
      local titleText = pandoc.write(pandoc.Pandoc(pandoc.Plain(content)), 'html')
      local heading = pandoc.Header(2, content, { el.attr.identifier, {"supplementary", "unnumbered"}, el.attr.attributes} )
      return heading
    end
  end
end

-- Blinding: redact author-identifying URLs when journal.blinded is true
local is_blinded = false

-- Patterns to redact (add more as needed)
local redact_patterns = {
  "github%.com/ANONYMIZED",
}

local function should_redact(text)
  for _, pat in ipairs(redact_patterns) do
    if text:find(pat) then return true end
  end
  return false
end

local redact_link = function(el)
  if is_blinded and should_redact(el.target) then
    return pandoc.Str("[REDACTED FOR REVIEW]")
  end
end

local redact_str = function(el)
  if is_blinded and should_redact(el.text) then
    return pandoc.Str("[REDACTED FOR REVIEW]")
  end
end

return {
  -- First pass: capture blinding status from metadata
  {
    Meta = function(meta)
      if meta.journal then
        local val = meta.journal.blinded
        if val == true or pandoc.utils.stringify(val) == "true" then
          is_blinded = true
        end
      end
    end
  },
  -- Second pass: apply formatting and redaction
  {
    Div = text_height_div,
    Header = processSupplementary,
    Link = redact_link,
    Str = redact_str
  }
}