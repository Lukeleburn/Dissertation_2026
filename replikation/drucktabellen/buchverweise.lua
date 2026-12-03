-- Die Ziele dieser Rückverweise stehen im Fazit der Dissertation.
-- Im separaten Tabellenheft sind die Hypothesencodes gewöhnliche Textlabels.
function Link(link)
  if link.target:match("^#ch10_text_h%d+$") then
    return link.content
  end
end
