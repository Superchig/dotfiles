local lowercase_letters_s = "abcdefghijklmnopqrstuvwxyz"
local uppercase_letters_s = "ABCDEFGHIJKLMNOPQRSTUVWXYZ"

local lowercase_letters = {}
local uppercase_letters = {}

local i = 1
while i <= #lowercase_letters_s do
  lowercase_letters[i] = lowercase_letters_s:sub(i, i)
  uppercase_letters[i] = uppercase_letters_s:sub(i, i)

  i = i + 1
end

local snippets = {}

local function create_arrow_snippet(letter)
  return {
    prefix = letter .. "a",
    body = "accent(" .. letter .. ", arrow)",
    desc = letter .. " with an arrow on top",
  }
end

for _, letter in ipairs(uppercase_letters) do
  table.insert(snippets, create_arrow_snippet(letter))

  for _, letter2 in ipairs(uppercase_letters) do
    table.insert(snippets, create_arrow_snippet(letter .. " " .. letter2))
  end
end

for _, letter in ipairs(lowercase_letters) do
  table.insert(snippets, create_arrow_snippet(letter))

  for _, letter2 in ipairs(lowercase_letters) do
    table.insert(snippets, create_arrow_snippet(letter .. " " .. letter2))
  end
end

table.insert(snippets, { prefix = "cl", body = "chevron.l", desc = "Chevron left" })
table.insert(snippets, { prefix = "cr", body = "chevron.r", desc = "Chevron right" })

return snippets
