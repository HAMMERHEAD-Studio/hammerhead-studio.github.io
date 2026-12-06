# ============================================================
# Simple template engine
#
# usage: awk -f template.awk <page> [<name>=<value> ...]
#        <name>=<value> overrides definitions in the page and the layout.
#
# ============================================================
# Example:
#
# Define variables
#
# {{ title=ultra cool title }}
# {{ description = super cool description }}
#
# Use variables
#
# <title>{{ title }}</title>
# <meta name="description" content="{{description}}">
# <p>{{ greeting | hello }}</p>
# ↓
# <title>ultra cool title</title>
# <meta name="description" content="super cool description">
# <p>hello</p>
#
# Variable starts with `#` are reserved
#
# {{ #include=<path> }}
# {{ #wrap=<path> }}
# {{ #wrap-end }}
# {{ #content }}
# ============================================================

function fail(msg) {
  if (path_stack["\001"] > 0) {
    msg = prettify_path(path_stack[path_stack["\001"] - 1]) ": " msg
  }
  print msg | "cat 1>&2"
  close("cat 1>&2")
  exit 1
}

function strip_head(s) {
  gsub(/^[[:space:]]+/, "", s)
  return s
}

function strip_tail(s) {
  gsub(/[[:space:]]+$/, "", s)
  return s
}

function strip(s) {
  return strip_head(strip_tail(s))
}

function skip_line(s,    c) {
  while (s != "") {
    c = substr(s, 1, 1)
    if (c !~ /[[:space:]]/) { break }
    s = substr(s, 2)
    if (c == "\n") { break }
  }
  return s
}

function push_stack(stack, value) {
  stack[stack["\001"]] = value
  stack["\001"] = stack["\001"] + 1
}

function pop_stack(stack,    n, value) {
  n = stack["\001"] - 1
  if (n < 0) { fail("internal error: path stack underflow") }
  value = stack[n]
  delete stack[n]
  stack["\001"] = n
  return value
}

function copy_array(base, result,    n) {
  split("", result)
  n = 0
  for (key in base) {
    result[key] = base[key]
    n++
  }
  return n
}

function prettify_path(p,    is_abs, n, a, i, m, parts, out) {
  is_abs = (substr(p, 1, 1) == "/")
  n = split(p, a, "/")
  m = 0
  for (i = 1; i <= n; i++) {
    if (a[i] == "" || a[i] == ".") { continue }
    if (a[i] == ".." && m > 0 && parts[m] != "..") {
      m--
      continue
    }
    if (a[i] == ".." && is_abs) { continue }
    m++
    parts[m] = a[i]
  }
  out = is_abs ? "/" : ""
  for (i = 1; i <= m; i++) { out = out (i > 1 ? "/" : "") parts[i] }
  return out == "" ? "." : out
}

function resolve_path(base, path,    i, dir) {
  if (path == "") { fail("empty include/wrap path") }
  if (substr(path, 1, 1) == "/") { return path }
  dir = ""
  for (i = length(base); i > 0; i--) {
    if (substr(base, i, 1) == "/") {
      dir = substr(base, 1, i)
      break
    }
  }
  if (dir == "") { dir = "./" }
  return dir path
}

function read_file(path,    s, line, r) {
  s = ""
  while ((r = (getline line < path)) > 0) {
    sub(/\r$/, "", line)
    s = s line "\n"
  }
  if (r < 0) { fail("cannot read: " path) }
  close(path)
  return s
}

# 0: found (exp_before, exp_content and exp_rest are set)
# 1: not found (exp_before = whole text)
# 2: unterminated "{{"
function take_expression(src,    start, end) {
  start = index(src, "{{")
  if (!start) {
    exp_before = src
    return 1
  }
  end = index(substr(src, start + 2), "}}")
  if (!end) { return 2 }
  exp_before = substr(src, 1, start - 1)
  exp_content = substr(src, start + 2, end - 1)
  exp_rest = substr(src, start + end +  3)
  return 0
}

# 0: found (token and token_rest set)
# 1: not found
function take_token(content) {
  content = strip_head(content)
  if (!match(content, /^#?[ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_-]+/)) {
    return 1
  }
  token = substr(content, 1, RLENGTH)
  token_rest = strip_head(substr(content, RLENGTH + 1))
  return 0
}

# 0: found or top-level unclosed (wrap_content and wrap_content_rest set)
# 1: not found
# 2: unterminated "{{"
function take_wrap_content(src,    level, before, rest, status) {
  level = 0
  before = ""
  rest = src
  while (1) {
    status = take_expression(rest)
    if (status == 1) {
      if (level == 0) {
        wrap_content = src
        wrap_content_rest = ""
        return 0
      }
      return 1
    }
    if (status == 2) { return 2 }
    status = take_token(exp_content)
    if (status == 1) {
      before = before exp_before "{{" exp_content "}}"
      rest = exp_rest
      continue
    }
    if (token == "#wrap") {
      before = before exp_before "{{" exp_content "}}"
      rest = exp_rest
      level++
      continue
    }
    if (token == "#wrap-end") {
      if (level != 0) {
        before = before exp_before "{{" exp_content "}}"
        rest = exp_rest
        level--
        continue
      }
      wrap_content = before exp_before
      wrap_content_rest = exp_rest
      return 0
    }
    before = before exp_before "{{" exp_content "}}"
    rest = exp_rest
  }
}

# ------------------------------------------------------------

function expand_expressions(src, path, depth, variables,    rest, out, status, inner_src, inner_variables, inner_path, value, content) {
  if (depth >= MAX_DEPTH) { fail("max include/wrap depth " MAX_DEPTH " exceeded") }
  rest = src
  out = ""
  push_stack(path_stack, path)
  while (1) {
    status = take_expression(rest)
    if (status == 1) {
      pop_stack(path_stack)
      return out exp_before
    }
    if (status == 2) { fail("unterminated '{{'") }
    status = take_token(exp_content)
    if (status == 1) { fail("invalid expression: " exp_content) }
    # include
    if (token == "#include") {
      if (substr(token_rest, 1, 1) != "=") {
        fail("#include needs a path: {{ #include = <path> }}")
      }
      inner_path = resolve_path(path, strip(substr(token_rest, 2)))
      inner_src = read_file(inner_path)
      rest = skip_line(exp_rest)
      out = out exp_before
      out = out expand_expressions(inner_src, inner_path, depth + 1, variables)
      continue
    }
    # wrap
    if (token == "#wrap") {
      if (substr(token_rest, 1, 1) != "=") {
        fail("#wrap needs a path: {{ #wrap = <path> }}")
      }
      inner_path = resolve_path(path, strip(substr(token_rest, 2)))
      inner_src = read_file(inner_path)
      out = out exp_before
      status = take_wrap_content(skip_line(exp_rest))
      if (status == 1) {
        fail("unclosed #wrap (only the outermost one may be left open at end of file)")
      }
      if (status == 2) { fail("unterminated '{{'") }
      rest = skip_line(wrap_content_rest)
      content = strip(expand_expressions(wrap_content, path, depth, variables))
      copy_array(variables, inner_variables)
      inner_variables["#content"] = content
      out = out expand_expressions(inner_src, inner_path, depth + 1, inner_variables)
      continue
    }
    # stray #wrap-end
    if (token == "#wrap-end") { fail("#wrap-end without #wrap") }
    # define variable
    if (token_rest != "" && substr(token_rest, 1, 1) == "=") {
      if (substr(token, 1, 1) == "#") { fail("names starting with # are reserved: " token) }
      if (!(token in static_variables)) {
        variables[token] = strip(substr(token_rest, 2))
      }
      rest = skip_line(exp_rest)
      out = out exp_before
      continue
    }
    # expand variable: {{ name }} or {{ name | default }}
    if (token_rest == "" || substr(token_rest, 1, 1) == "|") {
      if (token in variables) {
        value = variables[token]
      } else if (token_rest != "") {
        value = strip(substr(token_rest, 2))
      } else {
        fail("undefined variable: " token)
      }
      rest = exp_rest
      out = out exp_before value
      continue
    }
    # anything else after the name
    fail("invalid expression: " exp_content)
  }
}

BEGIN {
  # Constants
  MAX_DEPTH = 32

  split("", path_stack)
  path_stack["\001"] = 0

  # `take_expression()` result
  exp_before = ""
  exp_content = ""
  exp_rest = ""

  # `take_token()` result
  token = ""
  token_rest = ""

  # `take_content()` result
  wrap_content = ""
  wrap_content_rest = ""

  # Variable tables
  split("", variables)
  split("", static_variables)
  # ------------------------------------------------------------

  if (ARGC < 2 || ARGV[1] == "-h" || ARGV[1] == "--help") {
    print "usage: awk -f template.awk <page> [<name>=<value> ...]" | "cat 1>&2"
    close("cat 1>&2")
    exit 1
  }
  path = resolve_path("./", ARGV[1])
  for (i = 2; i < ARGC; i++) {
    arg = ARGV[i]
    eq = index(arg, "=")
    cmd_name = substr(arg, 1, eq - 1)
    if (!eq || cmd_name == "" || cmd_name ~ /[[:space:]]/) {
      fail("invalid variable argument: " arg)
    }
    variables[cmd_name] = substr(arg, eq + 1)
    static_variables[cmd_name] = 1
  }

  out = expand_expressions(read_file(path), path, 0, variables)
  printf "%s", out
}
