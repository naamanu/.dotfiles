-- CI check: every module under lua/naamanu must load.
--
-- core/init.lua wraps each module in a pcall so a broken one cannot stop the
-- editor from starting, which also means `nvim --headless +qa` exits 0 with a
-- broken config. Requiring each module again here surfaces the error a failed
-- module hit and loads the ones nothing requires at startup.
local root = vim.fn.stdpath("config") .. "/lua/"
local files = vim.fn.globpath(root, "naamanu/**/*.lua", false, true)
if #files == 0 then
  io.stderr:write("no modules found under " .. root .. "\n")
  vim.cmd("cquit 1")
end

local failed = 0
for _, file in ipairs(files) do
  local name = file:sub(#root + 1, -5):gsub("/init$", ""):gsub("/", ".")
  -- A module that errored leaves require's "loading" sentinel behind (LuaJIT
  -- shows it as a number), which would hide the real error behind "loop or
  -- previous error". Drop it so require runs the module again.
  local loaded = package.loaded[name]
  if type(loaded) == "userdata" or type(loaded) == "number" then
    package.loaded[name] = nil
  end
  local ok, err = pcall(require, name)
  if not ok then
    failed = failed + 1
    io.stderr:write(("FAIL %s: %s\n"):format(name, err))
  end
end

if vim.v.errmsg ~= "" then
  failed = failed + 1
  io.stderr:write("FAIL v:errmsg: " .. vim.v.errmsg .. "\n")
end

io.stderr:write(("%d modules checked, %d failed\n"):format(#files, failed))
if failed > 0 then
  vim.cmd("cquit 1")
end
