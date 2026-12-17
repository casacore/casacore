// # tString.cc: This program tests Strings
// # Copyright (C) 1993-1999,2000,2001,2002,2003
// # Associated Universities, Inc. Washington DC, USA.
// #
// # This program is free software; you can redistribute it and/or modify it
// # under the terms of the GNU General Public License as published by the Free
// # Software Foundation; either version 2 of the License, or (at your option)
// # any later version.
// #
// # This program is distributed in the hope that it will be useful, but WITHOUT
// # ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
// # FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for
// # more details.
// #
// # You should have received a copy of the GNU General Public License along
// # with this program; if not, write to the Free Software Foundation, Inc.,
// # 675 Massachusetts Ave, Cambridge, MA 02139, USA.
// #
// # Correspondence concerning AIPS++ should be addressed as follows:
// #        Internet email: casa-feedback@nrao.edu.
// #        Postal address: AIPS++ Project Office
// #                        National Radio Astronomy Observatory
// #                        520 Edgemont Road
// #                        Charlottesville, VA 22903-2475 USA

// # Includes

#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/Utilities/Regex.h>
#include <casacore/casa/Utilities/Assert.h>
// Next one for atoi and atof
#include <casacore/casa/stdlib.h>
#include <casacore/casa/iostream.h>
#include <casacore/casa/sstream.h>
#include <algorithm>
#include <unordered_set>
#include <string>

#include <casacore/casa/namespace.h>

namespace {
// Generally used variables
std::string X = "Hello";
std::string Y = "world";
std::string N = "123";
std::string c;
const char* s = ",";
Regex r("e[a-z]*o");
}  // namespace

void decltest() {
  std::string x;
  cout << "an empty String:" << x << endl;
  AlwaysAssertExit(x == "");

  std::string y = "Hello";
  cout << "A string initialized to Hello:" << y << endl;
  AlwaysAssertExit(y == "Hello");

  if (y[y.length() - 1] == 'o') y = y + '\n';
  AlwaysAssertExit(y == "Hello\n");
  y = "Hello";

  std::string a = y;
  cout << "A string initialized to previous string:" << a << endl;
  AlwaysAssertExit(a == "Hello");
  AlwaysAssertExit(a == y);

  std::string b(a.substr(1, 2));
  cout << "A string initialized to previous string.substr(1, 2):" << b << endl;
  AlwaysAssertExit(b == "el");

  char ch = '@';
  std::string z(1, ch);
  cout << "A string initialized to @:" << z << endl;
  AlwaysAssertExit(z == "@");

  std::string n = "20";
  cout << "A string initialized to dec(20):" << n << endl;
  AlwaysAssertExit(n == "20");

  int i = atoi(n.c_str());
  double f = atof(n.c_str());
  cout << "n = " << n << " atoi(n) = " << i << " atof(n) = " << f << endl;
  AlwaysAssertExit(i == 20);
  AlwaysAssertExit(f == 20);
}

void cattest() {
  std::string x = X;
  std::string y = Y;
  std::string z = x + y;
  cout << "z = x + y = " << z << endl;
  AlwaysAssertExit(z == "Helloworld");

  x += y;
  cout << "x += y; x = " << x << endl;
  AlwaysAssertExit(x == "Helloworld");

  y = Y;
  x = X;
  y.insert(0, x);
  cout << "y.insert(0, x); y = " << y << endl;
  AlwaysAssertExit(y == "Helloworld");

  x = X;
  y = Y;
  z = x + s + ' ' + y.substr(y.find('w')) + ".";
  cout << "z = x + s +  + y.substr(y.find(w)) + . = " << z << endl;
  AlwaysAssertExit(z == "Hello, world.");
}

void comparetest() {
  std::string x = X;
  std::string y = Y;
  std::string n = N;
  std::string z = x + y;

  AlwaysAssertExit(x != y);
  AlwaysAssertExit(x == "Hello");
  AlwaysAssertExit(x != z.substr(0, 4));
  AlwaysAssertExit(x < y);
  AlwaysAssertExit(!(x >= z.substr(0, 6)));
  AlwaysAssertExit(StringContains(x, "He"));
  AlwaysAssertExit(StringContains(z, x));
  AlwaysAssertExit(RegexIndex(x, r) != std::string::npos);

  AlwaysAssertExit(!(RegexMatches(x, r)));
  AlwaysAssertExit(RegexMatches(x, RXalpha));
  AlwaysAssertExit(!(RegexMatches(n, RXalpha)));
  AlwaysAssertExit(RegexMatches(n, RXint));
  AlwaysAssertExit(RegexMatches(n, RXdouble));

  AlwaysAssertExit(x.find("lo") == 3);
  AlwaysAssertExit(x.find('l', 2) == 2);
  AlwaysAssertExit(x.rfind('l') == 3);
  AlwaysAssertExit(RegexIndex(x, r) == 1);
  AlwaysAssertExit(RegexIndex(x, r, -2) == 1);

  AlwaysAssertExit(x.find("el", 1) != std::string::npos);
  AlwaysAssertExit(StringContains(x, "el"));

  AlwaysAssertExit(common_prefix(x, "Help") == "Hel");
  AlwaysAssertExit(common_suffix(x, "to") == "o");

  AlwaysAssertExit(fcompare(x, "hello") == 0);
  AlwaysAssertExit(fcompare(x, "hellox") < 0);
  AlwaysAssertExit(fcompare(x, "hell") > 0);
  AlwaysAssertExit(fcompare(x, "hELlo") == 0);
  AlwaysAssertExit(fcompare(x, "hElp") < 0);
}

void substrtest() {
  std::string x = X;

  char ch = x[0];
  cout << "ch = x[0] = " << ch << endl;
  AlwaysAssertExit(ch == 'H');

  std::string z = x.substr(2, 3);
  cout << "z = x.substr(2, 3) = " << z << endl;
  AlwaysAssertExit(z.length() == 3);
  AlwaysAssertExit(z == "llo");

  std::string z1 = x.substr(2, 4);
  cout << "z1 = x.substr(2, 4) = " << z1 << endl;
  AlwaysAssertExit(z1.length() == 3);
  AlwaysAssertExit(z1 == "llo");

  std::string z2 = x.substr(5, 3);
  cout << "z2 = x.substr(5, 3) = \"" << z2 << "\"" << endl;
  AlwaysAssertExit(z2.length() == 0);
  AlwaysAssertExit(z2 == "");

  x.replace(2, 2, "r");
  cout << "x.replace(2, 2, r); x = " << x << endl;
  AlwaysAssertExit(x == "Hero");

  x = X;
  x.replace(0, 1, "j");
  cout << "x.replace(0, 1, j); x = " << x << endl;
  AlwaysAssertExit(x == "jello");

  x = X;
  x.replace(x.find("He"), 2, "je");
  cout << "x.replace(x.find(He), 2, je); x = " << x << endl;
  AlwaysAssertExit(x == "jello");

  x = X;
  x.replace(x.rfind('l'), 1, "i");
  cout << "x.replace(x.rfind(l), 1, i); x = " << x << endl;
  AlwaysAssertExit(x == "Helio");

  x = X;
  z = RegexSubStr(x, r);
  cout << "z = RegexSubStr(x, r) = " << z << endl;
  AlwaysAssertExit(z == "ello");

  z = GetStringUpToExcluding(x, "o");
  cout << "z = GetStringUpToExcluding(x, o) = " << z << endl;
  AlwaysAssertExit(z == "Hell");
  x.replace(0, x.find("ll"), "Bri");
  cout << "x.replace(0, x.find(ll), Bri); x = " << x << endl;
  AlwaysAssertExit(x == "Brillo");

  x = X;
  z = x.substr(0, 2);
  cout << "z = x.substr(0, 2) = " << z << endl;
  AlwaysAssertExit(z == "He");

  z = GetStringAfter(x, "Hel");
  cout << "z = GetStringAfter(x, Hel) = " << z << endl;
  AlwaysAssertExit(z == "lo");
  x.replace(x.find("Hel") + 3, std::string::npos, "p");
  cout << "x.replace(x.find(Hel) + 3, npos, p); x = " << x << endl;
  AlwaysAssertExit(x == "Help");

  x = X;
  z = x.substr(4);
  cout << "z = x.substr(4) = " << z << endl;
  AlwaysAssertExit(z == "o");

  z = "  a bc";
  z.erase(0, RegexSubStr(z, RXwhite).size());
  cout << "z =   a bc; z.erase(0, RegexSubStr(z, RXwhite).size()); z =" << z << endl;
  AlwaysAssertExit(z == "a bc");
}

void utiltest() {
  std::string x = X;

  size_t matches = ReplaceAllInPlace(x, "l", "ll");

  cout << "ReplaceAllInPlace(x, l, ll); x = " << x << endl;
  AlwaysAssertExit(matches == 2);
  AlwaysAssertExit(x == "Hellllo");

  x = X;
  matches = RegexReplaceAll(x, r, "ello should have been replaced by this string");
  cout << "RegexReplaceAll(x, r, ...); x = " << x << endl;
  AlwaysAssertExit(matches == 1);
  AlwaysAssertExit(x == "Hello should have been replaced by this string");

  matches = RegexReplaceAll(x, RXwhite, "#");
  cout << "RegexReplaceAll(x, RXwhite, #); x = " << x << endl;
  AlwaysAssertExit(matches == 7);

  std::string z = X + Y;
  EraseStringFrom(z, "loworl");
  cout << "z = x+y; EraseStringFrom(z, loworl); z = " << z << endl;
  AlwaysAssertExit(z == "Held");

  x = X;
  z = reverse(x);
  cout << "reverse(x) = " << z << endl;
  AlwaysAssertExit(z == "olleH");

  std::reverse(x.begin(), x.end());
  cout << "std::reverse(x.begin(), x.end()) = " << x << endl;
  AlwaysAssertExit(x == z);

  x = X;
  z = upcase(x);
  cout << "upcase(x) = " << z << endl;
  AlwaysAssertExit(z == "HELLO");

  z = downcase(x);
  cout << "downcase(x) = " << z << endl;
  AlwaysAssertExit(z == "hello");

  z = capitalize(x);
  cout << "capitalize(x) = " << z << endl;
  AlwaysAssertExit(z == "Hello");

  z = replicate('*', 10);
  cout << "z = replicate(*, 10) = " << z << endl;
  AlwaysAssertExit(z == "**********");
  AlwaysAssertExit(z.length() == 10);
}

void splittest() {
  std::string z = "This string\thas\nfive words";
  cout << "z = " << z << endl;
  std::string w[10];
  int nw = split(z, w, 10, RXwhite);
  AlwaysAssertExit(nw == 5);
  cout << "from split(z, RXwhite, w, 10), n words = " << nw << ":\n";
  for (int i = 0; i < nw; ++i) {
    cout << w[i] << endl;
  }
  AlwaysAssertExit(w[0] == "This");
  AlwaysAssertExit(w[1] == "string");
  AlwaysAssertExit(w[2] == "has");
  AlwaysAssertExit(w[3] == "five");
  AlwaysAssertExit(w[4] == "words");
  AlwaysAssertExit(w[5] == "");

  z = join(w, nw, "/");
  cout << "z = join(w, nw, /); z =" << z << endl;
  AlwaysAssertExit(z == "This/string/has/five/words");
}

void iotest() {
  std::string z = "Della and the Dealer\n and a dog named Jake,\n and a cat named Kalamazoo";
  cout << "word =" << z << " ";
  cout << "length = " << z.length() << endl;
  ostringstream os;
  os << "Test stream: " << "length = " << z.length();
  std::string zx = os.str();
  cout << zx << endl;
}

void identitytest(std::string a, std::string b) {
  std::string x = a;
  std::string y = b;
  x += b;
  y.insert(0, a);
  AlwaysAssertExit((a + b) == x);
  AlwaysAssertExit((a + b) == y);
  AlwaysAssertExit(x == y);
  AlwaysAssertExit(GetStringAfter(x, a) == b);
  AlwaysAssertExit(GetStringUpToExcluding(x, b, 4) == a);
  AlwaysAssertExit(GetStringFrom(x, a) == x);
  AlwaysAssertExit(GetStringUpToIncluding(x, b, x.size()) == x);
  AlwaysAssertExit(x.substr(x.find(a), a.size()) == a);
  AlwaysAssertExit(x.substr(x.find(b), b.size()) == b);

  AlwaysAssertExit(reverse(x) == reverse(b) + reverse(a));

  AlwaysAssertExit((a + b + a) == (a + (b + a)));

  EraseStringFrom(x, b);
  AlwaysAssertExit(x == a);

  y.replace(0, y.find(b, 2), b);
  AlwaysAssertExit(y == (b + b));
  y.replace(y.find(b), b.size(), a);
  AlwaysAssertExit(y == (a + b));

  x = a + reverse(a);
  for (int i = 0; i < 7; ++i) {
    y = x;
    x += x;
    AlwaysAssertExit(x == reverse(x));
    AlwaysAssertExit(x.find(y) == 0);
  }
}

void freqtest() {
  std::string x = "Hello World";
  std::string y = x.substr(0, 5);
  AlwaysAssertExit(std::count(x.begin(), x.end(), 'l') == 3);
  AlwaysAssertExit(SubStringCount(x, "lo") == 1);
  AlwaysAssertExit(SubStringCount(x, x) == 1);
  AlwaysAssertExit(SubStringCount(x, y) == 1);
}

void toDouble() {
  std::string x = "1.5";
  double y = StringToDouble(x);
  AlwaysAssertExit(y == 1.5);
  x = "frodo";
  AlwaysAssertExit(StringToDouble(x) == 0);
  bool ok = false;
  try {
    y = StringToDouble(x, true);
  } catch (const std::exception&) {
    ok = true;
  }
  AlwaysAssertExit(ok);
}

void toFloat() {
  std::string x = "1.5";
  float y = StringToFloat(x);
  AlwaysAssertExit(y == 1.5);
  x = "1.5 aa";
  AlwaysAssertExit(StringToFloat(x) == 1.5);
  bool ok = false;
  try {
    y = StringToFloat(x, true);
  } catch (const std::exception&) {
    ok = true;
  }
  AlwaysAssertExit(ok);
}

void toInt() {
  std::string x = "4";
  int y = StringToInt(x);
  AlwaysAssertExit(y == 4);
  x = "-12";
  y = StringToInt(x);
  AlwaysAssertExit(y == -12);
  x = "6.9999";
  AlwaysAssertExit(StringToInt(x) == 6);
  bool ok = false;
  try {
    y = StringToInt(x, true);
  } catch (const std::exception&) {
    ok = true;
  }
  AlwaysAssertExit(ok);
}

void trim() {
  std::string myString = "\t  \t  \n\r  my string \n\r \t ";
  TrimInPlace(myString);
  AlwaysAssertExit(myString == "my string");
  myString = "\t  \t  \n\r  my string";
  TrimInPlace(myString);
  AlwaysAssertExit(myString == "my string");
  myString = "my string \n\r \t ";
  TrimInPlace(myString);
  AlwaysAssertExit(myString == "my string");
  myString = "\n \t\t\r  ";
  TrimInPlace(myString);
  AlwaysAssertExit(myString.empty());
  myString = "    ";
  TrimInPlace(myString);
  AlwaysAssertExit(myString.empty());
}

void startsWith() {
  std::string myString = "Gozer the Destroyer";
  AlwaysAssertExit(myString.starts_with("G"));
  AlwaysAssertExit(myString.starts_with("Gozer t"));
  AlwaysAssertExit(!myString.starts_with("oz"));
}

int main() {
  decltest();
  cattest();
  comparetest();
  substrtest();
  utiltest();
  splittest();
  freqtest();
  identitytest(X, X);
  identitytest(X, Y);
  identitytest(X + Y + N + X + Y + N,
               "A string that will be used in identitytest but is otherwise "
               "just another useless string.");
  iotest();
  toDouble();
  toFloat();
  toInt();
  trim();
  startsWith();
  {
    // Test that strings work as keys in unordered sets.
    std::unordered_set<std::string> sset;
    sset.insert("abc");
    AlwaysAssertExit(sset.size() == 1);
    AlwaysAssertExit(sset.find("abc") != sset.end());
    AlwaysAssertExit(sset.find("abd") == sset.end());
  }
  cout << "\nEnd of test\n";
  return (0);
}
