-- mod-version:3
-- Dockerfile / Containerfile syntax. Not in lite-xl-plugins, so kept here.

local syntax = require "core.syntax"

syntax.add {
  name = "Dockerfile",
  files = {
    PATHSEP .. "Dockerfile$", PATHSEP .. "Dockerfile%.[%w_%-]+$", "%.[Dd]ockerfile$",
    PATHSEP .. "Containerfile$", PATHSEP .. "Containerfile%.[%w_%-]+$",
  },
  comment = "#",
  patterns = {
    { pattern = "^%s*#.*",                 type = "comment"  },
    { pattern = { '"', '"', "\\" },        type = "string"   },
    { pattern = { "'", "'" },              type = "string"   },
    { pattern = "%$%b{}",                  type = "keyword2" },
    { pattern = "%$[%a_][%w_]*",           type = "keyword2" },
    { pattern = "%-%-[%a%-]+",             type = "function" }, -- --from=, --chmod=
    { pattern = "%f[%w_]%d+%f[^%w_]",      type = "number"   },
    { pattern = "[%a_][%w_]*",             type = "symbol"   },
  },
  symbols = {
    ["FROM"] = "keyword", ["AS"] = "keyword", ["RUN"] = "keyword", ["CMD"] = "keyword",
    ["LABEL"] = "keyword", ["MAINTAINER"] = "keyword", ["EXPOSE"] = "keyword",
    ["ENV"] = "keyword", ["ADD"] = "keyword", ["COPY"] = "keyword",
    ["ENTRYPOINT"] = "keyword", ["VOLUME"] = "keyword", ["USER"] = "keyword",
    ["WORKDIR"] = "keyword", ["ARG"] = "keyword", ["ONBUILD"] = "keyword",
    ["STOPSIGNAL"] = "keyword", ["HEALTHCHECK"] = "keyword", ["SHELL"] = "keyword",
  },
}
