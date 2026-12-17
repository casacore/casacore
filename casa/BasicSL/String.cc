// # String.cc: String utilities
// # Copyright (C) 2001,2002,2003
// # Associated Universities, Inc. Washington DC, USA.
// #
// # This library is free software; you can redistribute it and/or modify it
// # under the terms of the GNU Library General Public License as published by
// # the Free Software Foundation; either version 2 of the License, or (at your
// # option) any later version.
// #
// # This library is distributed in the hope that it will be useful, but WITHOUT
// # ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
// # FITNESS FOR A PARTICULAR PURPOSE.  See the GNU Library General Public
// # License for more details.
// #
// # You should have received a copy of the GNU Library General Public License
// # along with this library; if not, write to the Free Software Foundation,
// # Inc., 675 Massachusetts Ave, Cambridge, MA 02139, USA.
// #
// # Correspondence concerning AIPS++ should be addressed as follows:
// #        Internet email: casa-feedback@nrao.edu.
// #        Postal address: AIPS++ Project Office
// #                        National Radio Astronomy Observatory
// #                        520 Edgemont Road
// #                        Charlottesville, VA 22903-2475 USA

#include <casacore/casa/BasicSL/String.h>

#include <casacore/casa/Utilities/Regex.h>
#include <casacore/casa/Exceptions/Error.h>

#include <algorithm>
#include <cstdarg>  // for va_start/end
#include <cstdio>   // for vsnprintf( )
#include <iostream>
#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

std::string FormatString(const char *picture, ...) {
  constexpr int BufferSize = 16384;
  char buffer[BufferSize];
  va_list vaList;
  va_start(vaList, picture);
  const int nUsed = vsnprintf(buffer, BufferSize, picture, vaList);
  va_end(vaList);
  std::string result(buffer);
  if (nUsed >= BufferSize) {
    result += "*TRUNCATED*";
  }
  return result;
}

#if defined(AIPS_SUN_NATIVE)
int ToUpper(int a) { return toupper(a); }
int ToLower(int a) { return tolower(a); }
#else
#define ToUpper toupper
#define ToLower tolower
#endif

bool RegexMatches(const std::string &str, const Regex &r, int pos) {
  const size_t l = (pos < 0) ? -pos : str.length() - pos;
  if (l > str.length()) return false;
  if (pos < 0) return r.fullMatch(str.c_str(), l);
  return r.fullMatch(str.c_str() + pos, l);
}

size_t RegexIndex(const std::string &str, const Regex &r, size_t startpos) {
  int unused;
  return r.search(str.c_str(), str.length(), unused, startpos);
}

std::string RegexSubStr(const std::string &str, const Regex &r, size_t startpos) {
  int mlen;
  size_t first = r.search(str.c_str(), str.length(), mlen, startpos);
  if (first == std::string::npos)
    return "";
  else
    return str.substr(first, mlen);
}

int RegexReplaceAll(std::string &str, const Regex &pat, const std::string &repl) {
  int nmatches(0);
  if (str.length() == 0) return nmatches;
  int pl;
  size_t si(0);
  int rl(repl.length());
  while (str.length() > si) {
    size_t pos = pat.find(str.c_str(), str.length(), pl, si);
    if (pos >= std::string::npos - 1 || pl <= 0)
      break;
    else {
      nmatches++;
      si = pos + rl;
      if (pos == 0 && si == 0) {  // could be problem with anchor at begin
        int pls;
        size_t ps = pat.find(str.c_str(), str.length(), pls, pl);  // try for begin
        if (ps >= std::string::npos - 1 || pls <= 0) {
          str.replace(pos, pl, repl);  // finish off if no more (anchored) match
          break;
        }
      }
      // Continue global substitution
      str.replace(pos, pl, repl);
    }
  }
  return nmatches;
}

// Global functions
std::string reverse(const std::string &str) {
  std::string s(str);
  std::reverse(s.begin(), s.end());
  return s;
}

std::string upcase(const std::string &str) {
  std::string s(str);
  std::transform(s.begin(), s.end(), s.begin(), ToUpper);
  return s;
}

std::string downcase(const std::string &str) {
  std::string s(str);
  std::transform(s.begin(), s.end(), s.begin(), ToLower);
  return s;
}

std::string capitalize(const std::string &str) {
  std::string s(str);
  CapitalizeStringInPlace(s);
  return s;
}

std::string trim(const std::string &str) {
  std::string s(str);
  TrimInPlace(s);
  return s;
}

std::string replicate(char c, std::string::size_type n) { return std::string(n, c); }

std::string replicate(const std::string &str, std::string::size_type n) {
  std::string t(str);
  t.reserve(n * str.length());
  while (--n > 0) t += str;
  return t;
}

int split(const std::string &str, std::string res[], int maxn, const std::string &sep) {
  int i(0);
  std::string::size_type pos(0);
  while (i < maxn && pos < str.length()) {
    std::string::size_type p = str.find(sep, pos);
    if (p == std::string::npos) p = str.length();
    res[i] = std::string(str, pos, p - pos);
    i++;
    pos = p + sep.length();
  }
  return i;
}

int split(const std::string &str, std::string res[], int maxn, const Regex &sep) {
  int i(0);
  std::string::size_type pos(0);
  int matchlen;
  while (i < maxn && pos < str.length()) {
    std::string::size_type p = sep.find(str.c_str(), str.length(), matchlen, pos);
    if (p == std::string::npos) p = str.length();
    res[i] = std::string(str, pos, p - pos);
    i++;
    pos = p + matchlen;
  }
  return i;
}

int split(const std::string &str, std::string res[], int maxn, const char sep) {
  return split(str, res, maxn, std::string(1, sep));
}

std::string common_prefix(const std::string &x, const std::string &y, int startpos) {
  if (static_cast<std::string::size_type>(startpos) == std::string::npos ||
      static_cast<std::string::size_type>(startpos) >= x.length() ||
      static_cast<std::string::size_type>(startpos) >= y.length())
    return std::string();
  std::string::const_iterator xs(x.begin() + startpos);
  std::string::const_iterator ys(y.begin() + startpos);
  std::string::size_type l(0);
  while (xs != x.end() && ys != y.end() && *xs++ == *ys++) l++;
  return std::string(x, startpos, l);
}

std::string common_suffix(const std::string &x, const std::string &y, int startpos) {
  if (startpos >= 0 || startpos + int(x.length()) < 0 || startpos + int(y.length()) < 0)
    return std::string();
  std::string::const_iterator xs(x.end() + startpos + 1);
  std::string::const_iterator ys(y.end() + startpos + 1);
  std::string::size_type l(0);
  while (xs != x.begin() && ys != y.begin() && *--xs == *--ys) l++;
  return std::string(x, x.length() + startpos + 1 - l, l);
}

std::string join(std::string src[], int n, const std::string &sep) {
  std::string x;
  for (int i = 0; i < n; i++) {
    x += src[i];
    if (i != n - 1) x += sep;
  }
  return x;
}

int fcompare(const std::string &x, const std::string &y) {
  // Determine minimum size and result in case characters compare equal.
  int res = 0;
  std::string::size_type sz = x.size();
  if (x.size() < y.size()) {
    res = -1;
  } else if (x.size() > y.size()) {
    res = 1;
    sz = y.size();
  }
  for (std::string::size_type i = 0; i < sz; ++i) {
    // Maybe it makes no sense to first test x[i] != y[i].
    char xc = tolower(x[i]);
    char yc = tolower(y[i]);
    if (xc < yc) {
      return -1;
    } else if (xc > yc) {
      return 1;
    }
  }
  return res;
  ///  x.downcase();
  ///  y.downcase();
  ///  return x.compare(y);
}

}  // namespace casacore
