-- Lazy Images ----
--
-- Pandoc filter for posts (see posts/_metadata.yml). Marks every image after
-- the first with loading="lazy", so the browser downloads it when the reader
-- scrolls near it.
--
-- A lazy image has no height until it loads, which would make links in the
-- table of contents land in the wrong place. The filter therefore reserves
-- the space with the image's aspect ratio. Images whose size cannot be read
-- (external files) are left alone.

local function read_file(path)
  local file = io.open(path, "rb")
  if not file then
    return nil
  end
  local content = file:read("a")
  file:close()
  return content
end

-- "/static/x.png" starts at the project root, "images/x.png" at the post
local function local_path(src)
  if src:match("^%a[%w+.-]*:") or src:match("^//") then
    return nil
  end
  local path = src:gsub("[?#].*$", ""):gsub("%%(%x%x)", function(hex)
    return string.char(tonumber(hex, 16))
  end)
  if path:sub(1, 1) == "/" then
    local root = quarto and quarto.project.directory or "."
    return root .. path
  end
  return path
end

local function image_size(src)
  local path = local_path(src)
  local content = path and read_file(path)
  if not content then
    return nil
  end
  local ok, size = pcall(pandoc.image.size, content)
  if ok and size.width > 0 and size.height > 0 then
    return size
  end
  return nil
end

local function css_width(width, size)
  if not width or width == "" then
    return size.width .. "px"
  elseif width:match("^[%d.]+$") then
    return width .. "px"
  end
  return width
end

local seen_first = false

local function set_lazy(img)
  if not seen_first then
    seen_first = true
    return nil
  end
  if img.attributes.loading or img.attributes.style then
    return nil
  end
  local height = img.attributes.height
  if height and height:match("%%$") then
    return nil -- relative to a parent without a height: reserves nothing
  end
  if not height then
    local size = image_size(img.src)
    if not size then
      return nil
    end
    -- Pandoc drops the width attribute when a style is present, so the
    -- style has to carry it
    img.attributes.style = string.format(
      "width: %s; aspect-ratio: auto %d / %d",
      css_width(img.attributes.width, size),
      size.width,
      size.height
    )
    img.attributes.width = nil
  end
  img.attributes.loading = "lazy"
  return img
end

return { { Image = set_lazy } }
