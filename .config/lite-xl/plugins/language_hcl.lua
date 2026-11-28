-- mod-version:3
-- HCL / Terraform / OpenTofu syntax. Not in lite-xl-plugins, so kept here.

local syntax = require "core.syntax"

syntax.add {
  name = "HCL",
  files = { "%.tf$", "%.tfvars$", "%.tftest%.hcl$", "%.hcl$", "%.nomad$", "%.pkr%.hcl$" },
  comment = "#",
  block_comment = { "/*", "*/" },
  patterns = {
    { pattern = "#.*",                         type = "comment"  },
    { pattern = "//.*",                        type = "comment"  },
    { pattern = { "/%*", "%*/" },              type = "comment"  },
    -- Heredocs with the usual EOF/EOT markers (Lua patterns have no backreferences).
    { pattern = { "<<%-?EOF", "^%s*EOF" },     type = "string"   },
    { pattern = { "<<%-?EOT", "^%s*EOT" },     type = "string"   },
    { pattern = { '"', '"', "\\" },            type = "string"   },
    { pattern = "0x%x+",                       type = "number"   },
    { pattern = "%d+%.?%d*",                   type = "number"   },
    -- Attribute names (`name =`).
    { pattern = "[%a_][%w_%-]*%s*%f[=]",       type = "function" },
    -- Function calls: lookup(...), var.x is handled by symbols below.
    { pattern = "[%a_][%w_:]*%f[(]",           type = "function" },
    { pattern = "[%+%-%*/%%<>!=&|%?:]",        type = "operator" },
    { pattern = "[%a_][%w_%-]*",               type = "symbol"   },
  },
  symbols = {
    -- Block types
    ["terraform"] = "keyword", ["provider"] = "keyword", ["resource"] = "keyword",
    ["data"] = "keyword", ["module"] = "keyword", ["variable"] = "keyword",
    ["output"] = "keyword", ["locals"] = "keyword", ["moved"] = "keyword",
    ["import"] = "keyword", ["removed"] = "keyword", ["check"] = "keyword",
    ["backend"] = "keyword", ["required_providers"] = "keyword",
    ["dynamic"] = "keyword", ["content"] = "keyword", ["lifecycle"] = "keyword",
    ["provisioner"] = "keyword", ["connection"] = "keyword",
    ["validation"] = "keyword", ["precondition"] = "keyword",
    ["postcondition"] = "keyword", ["run"] = "keyword", ["assert"] = "keyword",
    -- Expressions
    ["for"] = "keyword", ["in"] = "keyword", ["if"] = "keyword",
    ["for_each"] = "keyword2", ["count"] = "keyword2", ["depends_on"] = "keyword2",
    ["each"] = "keyword2", ["var"] = "keyword2", ["local"] = "keyword2",
    ["self"] = "keyword2", ["path"] = "keyword2",
    -- Types
    ["string"] = "keyword2", ["number"] = "keyword2", ["bool"] = "keyword2",
    ["list"] = "keyword2", ["map"] = "keyword2", ["set"] = "keyword2",
    ["object"] = "keyword2", ["tuple"] = "keyword2", ["any"] = "keyword2",
    -- Literals
    ["true"] = "literal", ["false"] = "literal", ["null"] = "literal",
  },
}
