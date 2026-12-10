// # Input.cc: A linked list of user input parameters
// # Copyright (C) 1993,1994,1995,1996,1999,2000,2001,2002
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

//  Class Input: the user interface

#include <casacore/casa/Inputs/Input.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/OS/EnvVar.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Arrays/Slice.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/Utilities/Regex.h>
#include <casacore/casa/iostream.h>

#include <string>
#include <string_view>

#if defined(TESTBED)
#define DEBUG 1
#endif

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

//
// The constructor does nothing more but read the users environment
// and add appropriate things to the linked list of Param`s
// This can be turned off by overriding the default `init' argument.
//

Input::Input(int createEnv) : is_closed(false), do_prompt(false), debug_level(0), p_count(0) {
  if (createEnv) {
    envCreate("DEBUG", "debug", "0");
    envCreate("HELP", "help", "0");

    debug_level = getInt("debug");
    if (debug(5)) {
      cout << "Input::Input: (debug=" << debug_level << ")\n";
    }
  } else {
    create("debug", "0", "Debug Level");
    create("help", "0");
  }
}

// Destructor
Input::~Input() {
  if (debug(5)) {
    cout << "INPUT> Destructing " << count() << " parameters\n";
  }
}

void Input::create(const std::string& key) { createPar(0, key, "", "", "", "", ""); }

void Input::create(const std::string& key, const std::string& value) {
  createPar(0, key, value, "", "", "", "");
}

void Input::create(const std::string& key, const std::string& value, const std::string& help) {
  createPar(0, key, value, help, "", "", "");
}

void Input::create(const std::string& key, const std::string& value, const std::string& help,
                   const std::string& type) {
  createPar(0, key, value, help, type, "", "");
}

void Input::create(const std::string& key, const std::string& value, const std::string& help,
                   const std::string& type, const std::string& range) {
  createPar(0, key, value, help, type, range, "");
}

void Input::create(const std::string& key, const std::string& value, const std::string& help,
                   const std::string& type, const std::string& range, const std::string& unit) {
  createPar(0, key, value, help, type, range, unit);
}

// CreatePar() is the workhorse function, it is a private member function

void Input::createPar(int system, const std::string& key, const std::string& value,
                      const std::string& help, const std::string& type, const std::string& range,
                      const std::string& unit) {
  if (is_closed) {
    std::string msg = "Input::createPar: " + key + ": Cannot create any more Parameters";
    throw(AipsError(msg));
  }

  int i = getParam(key);
  if (i >= 0) {
    std::string msg = "Input:cCreatePar: " + key + ": Parameters already exists.";
    throw(AipsError(msg));
  }

  if (key == "help") {
    if (value == "prompt") {
      do_prompt = true;
    }
    help_mode = value;
  }

  if (debug(5)) {
    cout << "Input::CreatePar: Creating new keyword " << key << "=" << value << "\n" << flush;
  }
  Param tmp(key, value, help, type, range, unit);
  if (system) {
    tmp.setSystem(true);
  } else {
    tmp.setIndex(++p_count);
  }
  parList_p.push_back(tmp);
}

void Input::close() {
  if (is_closed) {
    std::string msg = "Input::Close: parameter creation is already closed.";
    throw(AipsError(msg));
  } else {
    is_closed = true;
  }
  if (debug(1)) {  // Display Param as: 'key=val: help'
    cout << "INPUT> Closing parameter creation: \n";
    cout << "INPUT> ----------------------------------------------------\n";
    for (const auto& x : parList_p) {
      cout << "INPUT> " << x.keyVal() << ": " << x.getHelp() << "\n";
    }
    cout << "INPUT>-----------------------------------------------------\n" << flush;
  }
}

// Query functions
double Input::getDouble(const std::string& key) {
  int i = getParam(key);
  if (i < 0) {
    std::string msg = "Input::GetDouble: Parameter " + key + " is unknown.";
    throw(AipsError(msg));
  }
  Param& x = parList_p[i];
  if (do_prompt && !x.isSystem()) {
    prompt(x);
  }
  return x.getDouble();
}

Block<double> Input::getDoubleArray(const std::string& key) {
  int i = getParam(key);
  if (i < 0) {
    std::string msg = "Input::GetDoubleArray: Parameter " + key + " is unknown.";
    throw(AipsError(msg));
  }
  Param& x = parList_p[i];
  if (do_prompt && !x.isSystem()) {
    prompt(x);
  }
  return x.getDoubleArray();
}

int Input::getInt(const std::string& key) {
  int i = getParam(key);
  if (i < 0) {
    std::string msg = "Input::GetInt: Parameter " + key + " is unknown.";
    throw(AipsError(msg));
  }
  Param& x = parList_p[i];
  if (do_prompt && !x.isSystem()) {
    prompt(x);
  }
  return x.getInt();
}

Block<int> Input::getIntArray(const std::string& key) {
  int i = getParam(key);
  if (i < 0) {
    std::string msg = "Input::GetIntArray: Parameter " + key + " is unknown.";
    throw(AipsError(msg));
  }
  Param& x = parList_p[i];
  if (do_prompt && !x.isSystem()) {
    prompt(x);
  }
  return x.getIntArray();
}

std::string Input::getString(const std::string& key) {
  int i = getParam(key);
  if (i < 0) {
    std::string msg = "Input::GetString: Parameter " + key + " is unknown.";
    throw(AipsError(msg));
  }
  Param& x = parList_p[i];
  if (do_prompt && !x.isSystem()) {
    prompt(x);
  }
  return x.getString();
}

bool Input::getBool(const std::string& key) {
  int i = getParam(key);
  if (i < 0) {
    std::string msg = "Input::GetBool: Parameter " + key + " is unknown.";
    throw(AipsError(msg));
  }
  Param& x = parList_p[i];
  if (do_prompt && !x.isSystem()) {
    prompt(x);
  }
  return x.getBool();
}

// Modifiers
bool Input::put(const std::string& key, const std::string& value) {
  std::string akey, avalue;

  if (debug(5)) {
    cout << "PUT> " << key << "=" << value << "\n";
  }
  int i = getParam(key);
  if (i < 0) {
    std::string msg = "Input::Put: parameter " + key + " is unknown.";
    throw(AipsError(msg));
  }
  Param& x = parList_p[i];
  x.put(value);
  return true;
}

bool Input::put(const std::string& key) {
  std::string k = key;  // Need non-const string
  const std::string::size_type inx = key.find('=');
  if (inx == std::string::npos) {
    std::string msg = "Input::Put: " + key + " is not a valid parameter.";
    throw(AipsError(msg));
  }
  return put(k.substr(0, inx), k.substr(inx + 1));
}

int Input::count() const { return parList_p.size(); }

void Input::version(const std::string& a_version) { version_id = a_version; }

void Input::announce() {
  if (debug(5)) {
    cout << getString("argv0") << " ";
    for (const auto& x : parList_p) {
      if (x.getIndex() > 0) {
        cout << x << " ";
      }
    }
    cout << "\n";
  }

  if (StringContains(help_mode, "prompt")) {
    do_prompt = true;
  }
  if (StringContains(help_mode, "keys")) {
    keys();
  }
  if (StringContains(help_mode, "exit")) {
    exit(0);
  }
  if (version_id.length() > 0) {  // Always announce ???
    cout << getString("argv0") << ": Version " << version_id << "\n";
  }
}

// Some private member functions we need

//
// Move to the current named Parameter; return 0 if none found
// A value >= 1 is the index (not used in K_ stuff)
//
int Input::getParam(const std::string& name) const {
  for (unsigned int i = 0; i < parList_p.size(); ++i) {
    if (parList_p[i].getKey() == name) {
      return i;
    }
  }
  return -1;
}

void Input::prompt(Param& x) const {
  if (x.getHelp().length() == 0) {
    std::string msg =
        "Input::Prompt: keyword=" + x.getKey() + " doesn't have an associated help field.";
    throw(AipsError(msg));
  }
  bool ok = false;
  char input[1024];
  while (ok == false) {
    cout << x.getHelp() << " [" << x.getString() << "]: " << x.getKey() << "=";
    cin.getline(input, 80);
    if (input[0] != 0) {
      std::string s = input;
      ok = x.put(s);
    } else {
      ok = true;
    }
  }
}

void Input::envCreate(const char* env, const std::string& key, const std::string& def) {
  std::string s(EnvironmentVariable::get(env));
  if (s.empty()) {
    s = def;
  }
  createPar(1, key, s, "-", "", "", "");
}

//      Show current key=val pairs, with program name
void Input::keys() {
  std::string p = getString("argv0");
  cout << p;

  for (const auto& x : parList_p) {
    if (!x.isSystem()) {
      cout << " " << x;
    }
  }
  cout << "\n";
}

// Swallow arguments, setting keyword=value pairs appropriately from command
// line arguments in either "keyword=value" or "-keyword value" format. Argv[0]
// is assumed to be the program name.
void Input::readArguments(int ac, char const* const* av) {
  int i;
  createPar(1, "argv0", av[0], "Program name", "", "", "");

  if (debug(5)) {
    cout << "MAIN> " << p_count << " program parameters\n";
  }
  close();  // close creation

  const std::string_view option = av[1] ? av[1] : "";
  // Show version on screen if -v or --version is given.
  if (option == "-v" || option == "--version") {
    cerr << av[0] << "  version " << version_id << endl;
    exit(1);
  }
  // Show parameters on screen if -h or --help given.
  if (option == "-h" || option == "--help") {
    cerr << av[0] << "  version " << version_id << endl;
    for (const auto& x : parList_p) {
      if (x.getIndex() > 0) {
        cerr << x.getKey() << ", " << x.getType() << ", ";
        if (!x.get().empty()) {
          cerr << '(' << x.get() << ')';
        }
        cerr << endl;
        if (!x.getHelp().empty()) {
          cerr << "    " << x.getHelp() << endl;
        }
      }
    }
    exit(1);
  }

  // Turn command line style inputs into keyword=value inputs
  //     ' -channels 64'  becomes  'channels=64'
  std::string thisarg;
  std::string keyandval;
  // Pass through keyword=value and turn -keyword value into keyword=value
  for (i = 1; i < ac; i++) {
    thisarg = av[i];
    // The next statement uses elem() rather than [] to cater for sgi-32b
    // problem
    if (thisarg[0] == '-') {
      if (i >= ac - 1) {
        throw(
            AipsError("Input::ReadArguments:"
                      "-keyword not followed by value"));
      }
      i++;  // Advance
      keyandval = thisarg.substr(1) + "=" + av[i];
    } else {
      keyandval = thisarg;
    }
    //	cout << "putting " << keyandval << endl;
    put(keyandval);  // Insert command line parameters
    if (keyandval.starts_with("debug=")) {
      debug_level = atoi(keyandval.substr(6).c_str());
    } else if (keyandval.starts_with("help=")) {
      help_mode = keyandval.substr(5);
    }
  }
  announce();  // Announce and possibly die here
}

Vector<bool> Input::makeMaskFromRanges(const std::string& ranges, unsigned int length,
                                       bool oneRelative) {
  const std::regex single("^[ \t]*[0-9]+[ \t]*$", 1);
  const std::regex range("^[ \t]*[0-9]+[ \t]*-[ \t]*[0-9]+[ \t]*$", 1);

  Vector<bool> mask(length);
  mask = false;

  // Step through the string, comma separated expression by comma separated
  // expression.
  int numberOfCommas = std::count(ranges.begin(), ranges.end(), ',');
  Block<std::string> expressions(numberOfCommas + 1);
  split(ranges, expressions.storage(), numberOfCommas + 1, ",");

  for (unsigned int i = 0; i < expressions.nelements(); i++) {
    // Validate
    if (!std::regex_search(expressions[i], single) && !std::regex_search(expressions[i], range)) {
      throw(
          AipsError("Input::makeMaskFromRanges - "
                    "invalid range:" +
                    expressions[i]));
    }
    int left, right;
    std::string::size_type inx = expressions[i].find('-');
    if (inx != std::string::npos) {
      left = atoi(expressions[i].substr(0, inx).c_str());
      right = atoi(expressions[i].substr(inx + 1).c_str());
    } else {
      left = right = atoi(expressions[i].c_str());
    }
    if (oneRelative) {
      left -= 1;
      right -= 1;
    }
    if (left + 1 > int(mask.nelements()) || right + 1 > int(mask.nelements()) || left > right) {
      throw(
          AipsError("Input::makeMaskFromRanges - "
                    "out of range or end<start " +
                    ranges));
    }
    mask(Slice(int(left), int(right - left + 1))) = true;
  }

  return mask;
}

}  // namespace casacore
