#include "compare.h"

#include <algorithm>
#include <cctype>
#include <clocale>
#include <cmath>
#include <cstdlib>
#include <fstream>
#include <functional>
#include <iostream>
#include <map>
#include <regex>
#include <sstream>

namespace {

bool is_ident(unsigned char c) {
  return std::isalnum(c) || c == '_';
}

bool is_exp(unsigned char c) {
  return c == 'e' || c == 'E' || c == 'd' || c == 'D';
}

bool is_space(unsigned char c) {
  return c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f' ||
         c == '\v';
}

// Parse a numeric literal at i. Accepts C and Fortran forms:
//   1  1.  1.5  .5  -9.8  0D0  -9.8D0  1.25e-10  1.D0
// A sign is part of the literal only when it is not glued to an
// identifier or a previous digit. Returns false without consuming.
bool parse_number(const std::string& s, size_t i, size_t& end, double& value) {
  if (i > 0 && is_ident(static_cast<unsigned char>(s[i - 1])))
    return false;

  size_t j = i;
  if (j < s.size() && (s[j] == '+' || s[j] == '-')) {
    if (j + 1 >= s.size())
      return false;
    ++j;
  }

  bool any = false;
  while (j < s.size() &&
         std::isdigit(static_cast<unsigned char>(s[j]))) {
    any = true;
    ++j;
  }

  if (j < s.size() && s[j] == '.') {
    size_t k = j + 1;
    bool frac = false;
    while (k < s.size() &&
           std::isdigit(static_cast<unsigned char>(s[k]))) {
      frac = true;
      ++k;
    }
    if (frac) {
      any = true;
      j = k;
    } else if (any) {
      unsigned char next = (j + 1 < s.size())
                               ? static_cast<unsigned char>(s[j + 1])
                               : 0;
      // "1.and." is the integer 1 followed by the Fortran operator.
      // "1.D0" and "1." are numeric literals.
      if (next == 0 || !std::isalpha(next) || is_exp(next))
        ++j;
    }
  }

  if (!any)
    return false;

  if (j < s.size() && is_exp(static_cast<unsigned char>(s[j]))) {
    size_t k = j + 1;
    if (k < s.size() && (s[k] == '+' || s[k] == '-'))
      ++k;
    size_t exp_digits = k;
    while (k < s.size() &&
           std::isdigit(static_cast<unsigned char>(s[k])))
      ++k;
    if (k > exp_digits)
      j = k;
  }

  std::string token = s.substr(i, j - i);
  for (char& c : token) {
    if (c == 'd' || c == 'D')
      c = 'e';
  }

  char* stop = nullptr;
  value = std::strtod(token.c_str(), &stop);
  if (stop != token.c_str() + token.size())
    return false;

  end = j;
  return true;
}

struct Tok {
  bool is_num = false;
  std::string text;
  double value = 0;
  int line = 1;
};

std::vector<Tok> tokenize(const std::string& text) {
  std::vector<Tok> out;
  int line = 1;
  size_t i = 0;
  while (i < text.size()) {
    unsigned char c = static_cast<unsigned char>(text[i]);
    if (c == '\n') {
      ++line;
      ++i;
      continue;
    }
    if (is_space(c)) {
      ++i;
      continue;
    }
    size_t end = i;
    double value = 0;
    if (parse_number(text, i, end, value)) {
      Tok t;
      t.is_num = true;
      t.text = text.substr(i, end - i);
      t.value = value;
      t.line = line;
      out.push_back(std::move(t));
      i = end;
      continue;
    }
    // Identifiers stay whole (`s1`, `sdstate`). Every other character is
    // its own token so spaces around operators do not matter.
    size_t j = i + 1;
    if (is_ident(c)) {
      j = i;
      while (j < text.size() &&
             is_ident(static_cast<unsigned char>(text[j])))
        ++j;
    }
    Tok t;
    t.text = text.substr(i, j - i);
    t.line = line;
    out.push_back(std::move(t));
    i = j;
  }
  return out;
}

std::string snippet(const std::vector<Tok>& toks, size_t at) {
  std::ostringstream os;
  size_t begin = at > 3 ? at - 3 : 0;
  size_t end = std::min(toks.size(), at + 4);
  for (size_t i = begin; i < end; ++i) {
    if (i)
      os << ' ';
    if (i == at)
      os << ">>>";
    os << toks[i].text;
    if (i == at)
      os << "<<<";
  }
  return os.str();
}

void replace_all(std::string& text, const std::string& from,
                 const std::string& to) {
  if (from.empty())
    return;
  size_t pos = 0;
  while ((pos = text.find(from, pos)) != std::string::npos) {
    text.replace(pos, from.size(), to);
    pos += to.size();
  }
}

// "(sdfast <VersionNumber> #<serial>)" is stamped on every generated
// file and on the info file. -V prints the same token inside
// "SD/FAST (sdfast <version> #<serial>)". VersionNumber changes with a
// release (2.2, B.2.8, 2.2a). The serial is a build constant and stays.
bool is_version_char(unsigned char c) {
  return std::isalnum(c) || c == '.';
}

void strip_sdfast_version(std::string& text) {
  const std::string key = "(sdfast ";
  size_t pos = 0;
  while (pos < text.size()) {
    size_t found = std::string::npos;
    for (size_t i = pos; i + key.size() <= text.size(); ++i) {
      bool match = true;
      for (size_t k = 0; k < key.size(); ++k) {
        char c = text[i + k];
        if (c >= 'A' && c <= 'Z')
          c = static_cast<char>(c - 'A' + 'a');
        if (c != key[k]) {
          match = false;
          break;
        }
      }
      if (match) {
        found = i;
        break;
      }
    }
    if (found == std::string::npos)
      return;
    size_t ver = found + key.size();
    size_t j = ver;
    while (j < text.size() &&
           is_version_char(static_cast<unsigned char>(text[j])))
      ++j;
    if (j == ver || j + 1 >= text.size() || text[j] != ' ' ||
        text[j + 1] != '#') {
      pos = found + 1;
      continue;
    }
    text.replace(ver, j - ver, "VERSION");
    pos = ver + 7;
  }
}

// "Generated <date time> by SD/FAST" -> "Generated TIMESTAMP by SD/FAST".
void strip_generated_dates(std::string& text) {
  const std::string key = "Generated";
  const std::string tail = "by SD/FAST";
  size_t pos = 0;
  while ((pos = text.find(key, pos)) != std::string::npos) {
    size_t by = text.find(tail, pos + key.size());
    size_t nl = text.find('\n', pos);
    if (by != std::string::npos && (nl == std::string::npos || by < nl) &&
        by > pos + key.size()) {
      text.replace(pos + key.size(), by - (pos + key.size()), " TIMESTAMP ");
      pos += key.size();
    } else {
      pos += key.size();
    }
  }
}

// sdgentime stores HHMMSS. It changes every second and is not physics.
void strip_gentime(std::string& text) {
  size_t pos = 0;
  while (pos < text.size()) {
    size_t found = std::string::npos;
    for (size_t i = pos; i + 5 <= text.size(); ++i) {
      char c0 = text[i];
      if ((c0 == 'g' || c0 == 'G') &&
          (text[i + 1] == 'e' || text[i + 1] == 'E') &&
          (text[i + 2] == 'n' || text[i + 2] == 'N') &&
          (text[i + 3] == 't' || text[i + 3] == 'T') &&
          (text[i + 4] == 'm' || text[i + 4] == 'M')) {
        found = i;
        break;
      }
    }
    if (found == std::string::npos)
      return;
    size_t j = found + 5;
    while (j < text.size() &&
           (text[j] == ' ' || text[j] == '\t'))
      ++j;
    if (j >= text.size() || text[j] != '=') {
      pos = found + 5;
      continue;
    }
    ++j;
    while (j < text.size() &&
           (text[j] == ' ' || text[j] == '\t'))
      ++j;
    size_t digits = j;
    while (j < text.size() &&
           std::isdigit(static_cast<unsigned char>(text[j])))
      ++j;
    if (j == digits) {
      pos = found + 5;
      continue;
    }
    text.replace(digits, j - digits, "TIMESTAMP");
    pos = digits + 9;
  }
}

// sdanal.c emits sdgentime(&i); if (i != HHMMSS) so the simplified
// analysis file can tell it was built in the same second as the
// dynamics file. That integer changes every run. The serial check
// (sdserialno / i != 10001) is stable and is left alone.
void strip_gentime_checks(std::string& text) {
  size_t pos = 0;
  while (pos < text.size()) {
    size_t found = std::string::npos;
    for (size_t i = pos; i + 7 <= text.size(); ++i) {
      bool match = true;
      const char* word = "gentime";
      for (int k = 0; k < 7; ++k) {
        char c = text[i + k];
        if (c >= 'A' && c <= 'Z')
          c = static_cast<char>(c - 'A' + 'a');
        if (c != word[k]) {
          match = false;
          break;
        }
      }
      if (match) {
        found = i;
        break;
      }
    }
    if (found == std::string::npos)
      return;
    size_t after = found + 7;
    size_t window = std::min(text.size(), after + 160);
    size_t op = std::string::npos;
    size_t op_len = 0;
    for (size_t i = after; i + 2 <= window; ++i) {
      if (text[i] == '!' && text[i + 1] == '=') {
        op = i;
        op_len = 2;
        break;
      }
      if (i + 4 <= window && text[i] == '.' &&
          (text[i + 1] == 'N' || text[i + 1] == 'n') &&
          (text[i + 2] == 'E' || text[i + 2] == 'e') && text[i + 3] == '.') {
        op = i;
        op_len = 4;
        break;
      }
    }
    if (op == std::string::npos) {
      pos = after;
      continue;
    }
    size_t j = op + op_len;
    while (j < text.size() && (text[j] == ' ' || text[j] == '\t'))
      ++j;
    size_t digits = j;
    while (j < text.size() &&
           std::isdigit(static_cast<unsigned char>(text[j])))
      ++j;
    if (j == digits) {
      pos = after;
      continue;
    }
    text.replace(digits, j - digits, "TIMESTAMP");
    pos = digits + 9;
  }
}

// END_COMPSUB prints "Used N seconds CPU time" and "N additional bytes
// of memory" from CPU_SECONDS() and BYTES_USED(). BYTES_USED is a host
// statistic (now always 0) and is not part of the equations. The
// add/multiply counts that follow are the real lock and stay.
void replace_number_before(std::string& text, const std::string& tail) {
  size_t pos = 0;
  while ((pos = text.find(tail, pos)) != std::string::npos) {
    size_t j = pos;
    while (j > 0 && (text[j - 1] == ' ' || text[j - 1] == '\t'))
      --j;
    size_t end = j;
    while (j > 0 &&
           (std::isdigit(static_cast<unsigned char>(text[j - 1])) ||
            text[j - 1] == '.'))
      --j;
    if (j < end)
      text.replace(j, end - j, "TIMESTAMP");
    pos += tail.size();
  }
}

void strip_cpu_trailer(std::string& text) {
  const std::string key = "CPU seconds used:";
  size_t pos = 0;
  while ((pos = text.find(key, pos)) != std::string::npos) {
    size_t nl = text.find('\n', pos);
    size_t end = nl == std::string::npos ? text.size() : nl;
    text.replace(pos, end - pos,
                 "CPU seconds used: TIMESTAMP  Memory used: TIMESTAMP bytes.");
    pos += key.size();
  }
}

} // namespace

bool numbers_close(double actual, double golden, double rel_tol,
                   double abs_tol) {
  if (std::isnan(actual) || std::isnan(golden))
    return std::isnan(actual) && std::isnan(golden);
  double diff = std::fabs(actual - golden);
  if (diff <= abs_tol)
    return true;
  double scale = std::max(std::fabs(actual), std::fabs(golden));
  return diff <= rel_tol * scale;
}

std::string basename_any(const std::string& path) {
  auto slash = path.find_last_of("/\\");
  if (slash == std::string::npos || slash + 1 >= path.size())
    return path;
  return path.substr(slash + 1);
}

std::string with_slashes(std::string path, char slash) {
  for (char& c : path) {
    if (c == '/' || c == '\\')
      c = slash;
  }
  return path;
}

std::string normalize_generated(std::string text,
                                const std::vector<std::string>& abs_paths) {
  std::string nl;
  nl.reserve(text.size());
  for (size_t i = 0; i < text.size(); ++i) {
    if (text[i] == '\r') {
      if (i + 1 < text.size() && text[i + 1] == '\n')
        ++i;
      nl.push_back('\n');
    } else {
      nl.push_back(text[i]);
    }
  }
  text.swap(nl);

  // Replace longer paths first so a directory prefix cannot shadow a file.
  std::vector<std::string> paths = abs_paths;
  std::sort(paths.begin(), paths.end(),
            [](const std::string& a, const std::string& b) {
              return a.size() > b.size();
            });
  for (const auto& path : paths) {
    if (path.empty())
      continue;
    std::string base = basename_any(path);
    if (base.empty())
      base = "INPUT";
    replace_all(text, path, base);
    replace_all(text, with_slashes(path, '/'), base);
    replace_all(text, with_slashes(path, '\\'), base);
  }

  strip_generated_dates(text);
  strip_sdfast_version(text);
  strip_gentime(text);
  strip_gentime_checks(text);
  strip_cpu_trailer(text);
  replace_number_before(text, " seconds CPU time");
  replace_number_before(text, " additional bytes of memory");
  return text;
}

std::string normalize_library(std::string text,
                              const std::vector<std::string>& abs_paths) {
  text = normalize_generated(std::move(text), abs_paths);
  replace_all(text, "Kane's formulation", "FORMULATION");
  replace_all(text, "Order(N) formulation", "FORMULATION");
  return text;
}

bool compare_texts(const std::string& actual, const std::string& golden,
                   const CompareOptions& opt, std::string& report) {
  // strtod honors LC_NUMERIC. Generated text always uses '.'.
  std::string previous = "C";
  if (const char* cur = std::setlocale(LC_NUMERIC, nullptr))
    previous = cur;
  std::setlocale(LC_NUMERIC, "C");

  auto actual_toks = tokenize(actual);
  auto golden_toks = tokenize(golden);

  std::setlocale(LC_NUMERIC, previous.c_str());

  std::ostringstream out;
  int reports = 0;
  bool ok = true;
  size_t n = std::min(actual_toks.size(), golden_toks.size());
  for (size_t i = 0; i < n; ++i) {
    const Tok& a = actual_toks[i];
    const Tok& g = golden_toks[i];
    bool match = false;
    if (a.is_num && g.is_num)
      match = numbers_close(a.value, g.value, opt.rel_tol, opt.abs_tol);
    else if (!a.is_num && !g.is_num)
      match = a.text == g.text;
    if (match)
      continue;
    ok = false;
    if (reports < opt.max_reports) {
      out << "token " << (i + 1) << " golden line " << g.line << " actual line "
          << a.line << "\n";
      out << "  golden: " << g.text << "\n";
      out << "  actual: " << a.text << "\n";
      if (a.is_num && g.is_num) {
        double diff = std::fabs(a.value - g.value);
        double scale = std::max(std::fabs(a.value), std::fabs(g.value));
        out << "  abs " << diff << " rel "
            << (scale == 0 ? 0 : diff / scale) << "\n";
      }
      out << "  golden context: " << snippet(golden_toks, i) << "\n";
      out << "  actual context: " << snippet(actual_toks, i) << "\n";
      ++reports;
    }
  }
  if (actual_toks.size() != golden_toks.size()) {
    ok = false;
    if (reports < opt.max_reports) {
      out << "token count golden " << golden_toks.size() << " actual "
          << actual_toks.size() << "\n";
      ++reports;
    }
  }
  if (!ok && reports >= opt.max_reports)
    out << "(further mismatches omitted)\n";
  report = out.str();
  return ok;
}

std::vector<double> extract_numbers(const std::string& text) {
  std::string previous = "C";
  if (const char* cur = std::setlocale(LC_NUMERIC, nullptr))
    previous = cur;
  std::setlocale(LC_NUMERIC, "C");
  std::vector<double> values;
  for (const auto& t : tokenize(text)) {
    if (t.is_num)
      values.push_back(t.value);
  }
  std::setlocale(LC_NUMERIC, previous.c_str());
  return values;
}

bool compare_number_lists(const std::vector<double>& actual,
                          const std::vector<double>& golden,
                          const CompareOptions& opt, std::string& report) {
  std::ostringstream out;
  bool ok = true;
  int reports = 0;
  size_t n = std::min(actual.size(), golden.size());
  for (size_t i = 0; i < n; ++i) {
    if (numbers_close(actual[i], golden[i], opt.rel_tol, opt.abs_tol))
      continue;
    ok = false;
    if (reports < opt.max_reports) {
      double diff = std::fabs(actual[i] - golden[i]);
      double scale = std::max(std::fabs(actual[i]), std::fabs(golden[i]));
      out << "value " << (i + 1) << " golden " << golden[i] << " actual "
          << actual[i] << " abs " << diff << " rel "
          << (scale == 0 ? 0 : diff / scale) << "\n";
      ++reports;
    }
  }
  if (actual.size() != golden.size()) {
    ok = false;
    out << "value count golden " << golden.size() << " actual " << actual.size()
        << "\n";
  }
  if (!ok && reports >= opt.max_reports)
    out << "(further mismatches omitted)\n";
  report = out.str();
  return ok;
}

namespace {

std::string regex_rewrite(const std::string& text, const std::regex& re,
                          const std::function<std::string(const std::smatch&)>& fn) {
  std::string out;
  size_t last = 0;
  for (auto it = std::sregex_iterator(text.begin(), text.end(), re);
       it != std::sregex_iterator(); ++it) {
    const std::smatch& m = *it;
    out.append(text, last, static_cast<size_t>(m.position()) - last);
    out += fn(m);
    last = static_cast<size_t>(m.position() + m.length());
  }
  out.append(text, last, std::string::npos);
  return out;
}

// &name[offset], including offset 0. That is what %Rname%(n%) prints.
std::string rewrite_subspans(const std::string& text) {
  static const std::regex re(
      R"(std::span\s*<[^<>]*>\s*\(\s*std::span\s*\(\s*([A-Za-z_][A-Za-z0-9_]*)\s*\)\s*\.subspan\s*\(\s*(\d+)\s*\)\s*\.data\s*\(\s*\)\s*,\s*[^()]*\))");
  return regex_rewrite(text, re, [](const std::smatch& m) {
    return "&" + m[1].str() + "[" + m[2].str() + "]";
  });
}

// A whole object C passed by name, narrowed to a smaller span.
std::string rewrite_rebinds(const std::string& text) {
  static const std::regex re(
      R"(std::span\s*<[^<>]*>\s*\(\s*std::span\s*\(\s*([A-Za-z_][A-Za-z0-9_]*)\s*\)\s*\.data\s*\(\s*\)\s*,\s*[^()]*\))");
  return regex_rewrite(text, re, [](const std::smatch& m) {
    return m[1].str();
  });
}

std::string rewrite_lambdas(const std::string& text) {
  const std::string key = "[this]";
  std::string out;
  size_t i = 0;
  while (i < text.size()) {
    size_t j = text.find(key, i);
    if (j == std::string::npos) {
      out.append(text, i, std::string::npos);
      break;
    }
    size_t brace = text.find('{', j);
    if (brace == std::string::npos) {
      out.append(text, i, std::string::npos);
      break;
    }
    size_t name_at = brace + 1;
    while (name_at < text.size() &&
           std::isspace(static_cast<unsigned char>(text[name_at])))
      ++name_at;
    size_t name_end = name_at;
    while (name_end < text.size() &&
           (std::isalnum(static_cast<unsigned char>(text[name_end])) ||
            text[name_end] == '_'))
      ++name_end;
    if (name_end == name_at || name_end >= text.size() || text[name_end] != '(') {
      out.append(text, i, j + key.size() - i);
      i = j + key.size();
      continue;
    }
    int depth = 0;
    size_t k = brace;
    for (; k < text.size(); ++k) {
      if (text[k] == '{')
        ++depth;
      else if (text[k] == '}') {
        --depth;
        if (depth == 0) {
          ++k;
          break;
        }
      }
    }
    out.append(text, i, j - i);
    out.append(text, name_at, name_end - name_at);
    i = k;
  }
  return out;
}

std::string rewrite_callbacks(const std::string& text) {
  static const std::regex re(
      R"(if\s*\(\s*([A-Za-z_][A-Za-z0-9_]*)\s*\)\s*\1\s*\(\s*\*this\s*,\s*)");
  return regex_rewrite(text, re, [](const std::smatch& m) {
    return m[1].str() + "(";
  });
}

std::string rewrite_data(const std::string& text) {
  static const std::regex re(
      R"(\b([A-Za-z_][A-Za-z0-9_]*)\s*\.data\s*\(\s*\))");
  return regex_rewrite(text, re, [](const std::smatch& m) {
    return m[1].str();
  });
}

/* sdseterr(routine, errnum) stores errnum in lasterr and routine in
 * lastrou, and only when lasterr is still zero. C++ sdvrot writes that
 * pair through pointers. Fold it back to the C call. */
std::string rewrite_vrot_error(std::string text) {
  static const std::regex re(
      R"(if\s*\(\s*\*lasterr\s*==\s*0\s*\)\s*\{\s*\*lasterr\s*=\s*([0-9]+)\s*;\s*\*lastrou\s*=\s*([0-9]+)\s*;\s*\})");
  return regex_rewrite(text, re, [](const std::smatch& m) {
    return "sdseterr(" + m[2].str() + "," + m[1].str() + ");";
  });
}

std::string prepare_cpp(std::string text) {
  text = rewrite_lambdas(std::move(text));
  text = rewrite_subspans(std::move(text));
  text = rewrite_rebinds(std::move(text));
  text = rewrite_callbacks(std::move(text));
  text = rewrite_data(std::move(text));
  text = rewrite_vrot_error(std::move(text));
  return text;
}

void skip_string(const std::string& s, size_t& i) {
  if (i >= s.size() || s[i] != '"')
    return;
  ++i;
  while (i < s.size() && s[i] != '"') {
    if (s[i] == '\\' && i + 1 < s.size())
      i += 2;
    else
      ++i;
  }
  if (i < s.size())
    ++i;
}

size_t find_function_body(const std::string& s, size_t paren) {
  int depth = 0;
  for (size_t i = paren; i < s.size(); ++i) {
    if (s[i] == '"') {
      skip_string(s, i);
      if (i == 0)
        break;
      --i;
      continue;
    }
    if (s[i] == '(')
      ++depth;
    else if (s[i] == ')')
      --depth;
    else if (s[i] == '{' && depth == 0)
      return i;
    else if (s[i] == ';' && depth == 0)
      return std::string::npos;
  }
  return std::string::npos;
}

size_t match_brace(const std::string& s, size_t open) {
  int depth = 0;
  for (size_t i = open; i < s.size(); ++i) {
    if (s[i] == '"') {
      skip_string(s, i);
      if (i == 0)
        break;
      --i;
      continue;
    }
    if (s[i] == '{')
      ++depth;
    else if (s[i] == '}') {
      --depth;
      if (depth == 0)
        return i;
    }
  }
  return std::string::npos;
}

std::string clean_body(std::string body) {
  const auto flags = std::regex::ECMAScript | std::regex::multiline;
  static const std::regex defines(R"(^[ \t]*#(?:define|undef)[^\n]*\n)",
                                  flags);
  static const std::regex step(
      R"(^[ \t]*static[ \t]+(?:double|float)[ \t]+step[ \t]*;[ \t]*\n)",
      flags);
  body = std::regex_replace(body, defines, "");
  body = std::regex_replace(body, step, "");
  return body;
}

struct FuncBody {
  std::string name;
  std::string body;
  size_t begin = 0;
  size_t end = 0;
};

std::vector<FuncBody> extract_functions(const std::string& text) {
  static const std::regex same_line(
      R"((?:^|\n)(?:void|int|double|float)[ \t]+(?:([A-Za-z_][A-Za-z0-9_]*)::)?([A-Za-z_][A-Za-z0-9_]*)[ \t]*\()");
  static const std::regex split_line(
      R"((?:^|\n)(?:void|int|double|float)[ \t]*\n[ \t]*(?:([A-Za-z_][A-Za-z0-9_]*)::)?([A-Za-z_][A-Za-z0-9_]*)[ \t]*\()");
  std::vector<FuncBody> found;
  auto collect = [&](const std::regex& re) {
    for (auto it = std::sregex_iterator(text.begin(), text.end(), re);
         it != std::sregex_iterator(); ++it) {
      const std::smatch& m = *it;
      std::string cls = m[1].str();
      std::string name = m[2].str();
      if (!cls.empty() && cls == name)
        continue;
      size_t paren = static_cast<size_t>(m.position() + m.length() - 1);
      size_t open = find_function_body(text, paren);
      if (open == std::string::npos)
        continue;
      size_t close = match_brace(text, open);
      if (close == std::string::npos)
        continue;
      FuncBody fn;
      fn.name = std::move(name);
      fn.begin = static_cast<size_t>(m.position());
      fn.end = close + 1;
      fn.body = clean_body(text.substr(open + 1, close - open - 1));
      found.push_back(std::move(fn));
    }
  };
  collect(same_line);
  collect(split_line);
  std::sort(found.begin(), found.end(),
            [](const FuncBody& a, const FuncBody& b) {
              return a.begin < b.begin;
            });
  std::vector<FuncBody> out;
  for (auto& fn : found) {
    bool inside = false;
    for (const auto& kept : out) {
      if (fn.begin >= kept.begin && fn.begin < kept.end) {
        inside = true;
        break;
      }
    }
    if (!inside)
      out.push_back(std::move(fn));
  }
  return out;
}

std::string grab_initializer(const std::string& text, const char* stem) {
  const std::string key = std::string(stem) + "_";
  size_t pos = 0;
  while ((pos = text.find(key, pos)) != std::string::npos) {
    size_t i = pos + key.size();
    while (i < text.size() &&
           std::isspace(static_cast<unsigned char>(text[i])))
      ++i;
    if (i < text.size() && text[i] == '=') {
      ++i;
      while (i < text.size() &&
             std::isspace(static_cast<unsigned char>(text[i])))
        ++i;
    }
    if (i < text.size() && text[i] == '{') {
      size_t close = match_brace(text, i);
      if (close == std::string::npos)
        return {};
      return text.substr(i, close - i + 1);
    }
    pos += key.size();
  }
  return {};
}

std::vector<std::string> alias_lines(const std::string& text) {
  std::vector<std::string> out;
  size_t i = 0;
  while (i < text.size()) {
    size_t nl = text.find('\n', i);
    size_t len = (nl == std::string::npos ? text.size() : nl) - i;
    std::string line = text.substr(i, len);
    if (line.find("#define") != std::string::npos &&
        line.find("(sdg") != std::string::npos) {
      size_t b = 0;
      while (b < line.size() &&
             std::isspace(static_cast<unsigned char>(line[b])))
        ++b;
      size_t e = line.size();
      while (e > b && std::isspace(static_cast<unsigned char>(line[e - 1])))
        --e;
      out.push_back(line.substr(b, e - b));
    }
    if (nl == std::string::npos)
      break;
    i = nl + 1;
  }
  std::sort(out.begin(), out.end());
  return out;
}

} // namespace

bool compare_cpp_to_c(const std::string& cpp_in, const std::string& c_in,
                      const CompareOptions& opt, std::string& report,
                      bool check_initializers) {
  std::string cpp = prepare_cpp(cpp_in);
  std::string c = c_in;
  std::ostringstream out;
  bool ok = true;

  if (check_initializers) {
    auto cpp_alias = alias_lines(cpp);
    auto c_alias = alias_lines(c);
    if (cpp_alias != c_alias) {
      ok = false;
      out << "field aliases differ (" << c_alias.size() << " C, "
          << cpp_alias.size() << " C++)\n";
    }
    for (const char* stem : {"sdgtopo", "sdginput"}) {
      std::string got = grab_initializer(cpp, stem);
      std::string want = grab_initializer(c, stem);
      if (got.empty() || want.empty()) {
        ok = false;
        out << "missing " << stem << " initializer (C++ " << !got.empty()
            << ", C " << !want.empty() << ")\n";
        continue;
      }
      std::string one;
      if (!compare_texts(got, want, opt, one)) {
        ok = false;
        out << stem << " initializer\n" << one;
      }
    }
  }

  auto cpp_fns = extract_functions(cpp);
  auto c_fns = extract_functions(c);
  std::map<std::string, const FuncBody*> cpp_by;
  std::map<std::string, const FuncBody*> c_by;
  for (const auto& fn : cpp_fns)
    cpp_by[fn.name] = &fn;
  for (const auto& fn : c_fns)
    c_by[fn.name] = &fn;
  for (const auto& [name, fn] : c_by) {
    /* These four are class methods in C++. The library no longer
     * defines them. Their C bodies are the global sdgerror_ path. */
    if (name == "sdseterr" || name == "sderror" || name == "sdprinterr" ||
        name == "sdclearerr")
      continue;
    auto it = cpp_by.find(name);
    if (it == cpp_by.end()) {
      ok = false;
      out << "C function missing from C++: " << name << "\n";
      continue;
    }
    std::string one;
    if (!compare_texts(it->second->body, fn->body, opt, one)) {
      ok = false;
      out << name << "\n" << one;
    }
  }
  for (const auto& [name, fn] : cpp_by) {
    (void)fn;
    if (!c_by.count(name)) {
      ok = false;
      out << "C++ function missing from C: " << name << "\n";
    }
  }
  report = out.str();
  return ok;
}

namespace {

int expect_match(const std::string& name, const std::string& actual,
                 const std::string& golden, bool should_pass,
                 const CompareOptions& opt = {}) {
  std::string report;
  bool pass = compare_texts(actual, golden, opt, report);
  if (pass == should_pass)
    return 0;
  std::cerr << "[FAIL] selfcheck " << name << " expected "
            << (should_pass ? "pass" : "fail") << "\n"
            << report;
  return 1;
}

} // namespace

int comparator_self_check() {
  int rc = 0;
  rc |= expect_match("identical", "a = 1.25;\n", "a = 1.25;\n", true);
  rc |= expect_match("last digit", "v = 1.23456789012345;\n",
                     "v = 1.23456789012346;\n", true);
  rc |= expect_match("rel 1e-6", "v = 1.00000000000000;\n",
                     "v = 1.00000100000000;\n", false);
  rc |= expect_match("token", "call sdstate(t,q,u)\n", "call sdstatx(t,q,u)\n",
                     false);
  rc |= expect_match("D vs E", "DATA X/-9.8D0/\n", "DATA X/-9.8E0/\n", true);
  rc |= expect_match("0D0 vs 0", "DATA X/0D0/\n", "DATA X/0.0/\n", true);
  rc |= expect_match("whitespace", "a = 1.0;\n", "a=1.0;\n", true);
  rc |= expect_match("near zero pass", "x=0;\n", "x=1e-15;\n", true);
  rc |= expect_match("near zero fail", "x=0;\n", "x=1e-6;\n", false);
  std::string gentime_a = "sdgentime(&i);\nif (i != 111213) {\n";
  std::string gentime_b = "sdgentime(&i);\nif (i != 235959) {\n";
  rc |= expect_match("gentime check", normalize_generated(gentime_a, {}),
                     normalize_generated(gentime_b, {}), true);
  std::string serial_a = "sdserialno(&i);\nif (i != 10001) {\n";
  std::string serial_b = "sdserialno(&i);\nif (i != 10002) {\n";
  rc |= expect_match("serial stays", normalize_generated(serial_a, {}),
                     normalize_generated(serial_b, {}), false);
  std::string mem_a =
      "Used 0.00 seconds CPU time,\n 0 additional bytes of memory.\n"
      " Equations contain   48 adds/subtracts/negates\n";
  std::string mem_b =
      "Used 0.02 seconds CPU time,\n 135168 additional bytes of memory.\n"
      " Equations contain   48 adds/subtracts/negates\n";
  rc |= expect_match("sbrk footer", normalize_generated(mem_a, {}),
                     normalize_generated(mem_b, {}), true);
  std::string ops_b =
      "Used 0.02 seconds CPU time,\n 135168 additional bytes of memory.\n"
      " Equations contain   49 adds/subtracts/negates\n";
  rc |= expect_match("op count stays", normalize_generated(mem_a, {}),
                     normalize_generated(ops_b, {}), false);
  std::string lib_kane =
      "Generated TIMESTAMP by SD/FAST, Kane's formulation\nvoid sdroot() {}\n";
  std::string lib_ordern =
      "Generated TIMESTAMP by SD/FAST, Order(N) formulation\nvoid sdroot() {}\n";
  rc |= expect_match("library banner", normalize_library(lib_kane, {}),
                     normalize_library(lib_ordern, {}), true);
  std::string lib_changed =
      "Generated TIMESTAMP by SD/FAST, Order(N) formulation\nvoid sdrootx() {}\n";
  rc |= expect_match("library body", normalize_library(lib_kane, {}),
                     normalize_library(lib_changed, {}), false);

  std::string stamp1 =
      "Generated  7-Nov-2026 19:44:06 by SD/FAST, Kane's formulation\n"
      "ROADMAP (/tmp/one/fbar.sd)\n"
      "    *gentm = 194406;\n"
      "Done. CPU seconds used: 0.01  Memory used: 135168 bytes.\n"
      "gk = -9.8;\n";
  std::string stamp2 =
      "Generated  1-Jan-1998 00:00:01 by SD/FAST, Kane's formulation\n"
      "ROADMAP (C:\\work\\models\\fbar.sd)\n"
      "    *gentm = 1;\n"
      "Done. CPU seconds used: 12.50  Memory used: 999 bytes.\n"
      "gk = -9.8;\n";
  std::string n1 = normalize_generated(stamp1, {"/tmp/one/fbar.sd"});
  std::string n2 = normalize_generated(stamp2, {"C:\\work\\models\\fbar.sd"});
  rc |= expect_match("stamps and paths", n1, n2, true);

  if (n1.find("194406") != std::string::npos ||
      n1.find("19:44:06") != std::string::npos ||
      n1.find("/tmp/one/") != std::string::npos) {
    std::cerr << "[FAIL] selfcheck normalize left a volatile fragment\n"
              << n1;
    rc |= 1;
  }

  std::string ver_22 =
      "(sdfast 2.2 #10001)\n"
      "C (sdfast 2.2 #10001)\n"
      "SD/FAST (sdfast 2.2 #10001)\n";
  std::string ver_b =
      "(sdfast B.2.8 #10001)\n"
      "C (sdfast B.2.8 #10001)\n"
      "SD/FAST (sdfast B.2.8 #10001)\n";
  std::string ver_n = normalize_generated(ver_22, {});
  rc |= expect_match("version banner", ver_n, normalize_generated(ver_b, {}),
                     true);
  if (ver_n.find("(sdfast VERSION #10001)") == std::string::npos ||
      ver_n.find("2.2") != std::string::npos) {
    std::cerr << "[FAIL] selfcheck version banner placeholder\n" << ver_n;
    rc |= 1;
  }
  std::string ver_other_serial =
      "(sdfast 2.2 #10002)\n"
      "C (sdfast 2.2 #10002)\n"
      "SD/FAST (sdfast 2.2 #10002)\n";
  rc |= expect_match("version serial stays", ver_n,
                     normalize_generated(ver_other_serial, {}), false);

  const char* cpp_fn =
      "void Pend::sdstatfunc() {\n"
      "    if (sduforce)\n"
      "        sduforce(*this, t, "
      "std::span<const double, kNq>(std::span(pos).data(), kNq), "
      "std::span<const double, kNu>(std::span(param).subspan(0).data(), kNu));\n"
      "    sdroot([this](double* vars, double* param, double* resid) {\n"
      "        sdstatfunc(std::span<double, 1>(vars, 1)); }, state.data(), param);\n"
      "    static double step;\n"
      "}\n"
      "Pend::Pend()\n"
      "    : sdgtopo_{\n"
      "    1,\n"
      "    -9.8,\n"
      "},\n"
      "      sdginput_{\n"
      "    3,\n"
      "}\n"
      "#define q (sdgstate_.q_)\n";
  const char* c_fn =
      "void sdstatfunc() {\n"
      "    sduforce(t, pos, &param[0]);\n"
      "    sdroot(sdstatfunc, state, param);\n"
      "}\n"
      "sdgtopo_t sdgtopo_ = {\n"
      "    1,\n"
      "    -9.8,\n"
      "};\n"
      "sdginput_t sdginput_ = {\n"
      "    3,\n"
      "};\n"
      "#define q (sdgstate_.q_)\n";
  std::string cpp_report;
  if (!compare_cpp_to_c(cpp_fn, c_fn, {}, cpp_report, true)) {
    std::cerr << "[FAIL] selfcheck cpp body\n" << cpp_report;
    rc |= 1;
  }
  const char* cpp_bad =
      "void Pend::sdstate() {\n"
      "    gk = -9.81;\n"
      "}\n";
  const char* c_bad =
      "void sdstate() {\n"
      "    gk = -9.8;\n"
      "}\n";
  if (compare_cpp_to_c(cpp_bad, c_bad, {}, cpp_report, false)) {
    std::cerr << "[FAIL] selfcheck cpp coefficient should differ\n";
    rc |= 1;
  }

  if (rc == 0)
    std::cout << "[PASS] comparator self-check\n";
  return rc == 0 ? 0 : 1;
}

int compare_path_files(const std::filesystem::path& actual,
                       const std::filesystem::path& golden) {
  std::ifstream ain(actual, std::ios::binary);
  std::ifstream gin(golden, std::ios::binary);
  if (!ain || !gin) {
    std::cerr << "[FAIL] cannot read " << actual << " or " << golden << "\n";
    return 1;
  }
  std::ostringstream abuf, gbuf;
  abuf << ain.rdbuf();
  gbuf << gin.rdbuf();
  std::string report;
  if (compare_texts(abuf.str(), gbuf.str(), {}, report)) {
    std::cout << "[PASS] " << actual << "\n";
    return 0;
  }
  std::cerr << "[FAIL] " << actual << " vs " << golden << "\n" << report;
  return 1;
}
