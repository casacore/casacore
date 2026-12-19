// # Aipsrc.h: Class to read the casa general resource files
// # Copyright (C) 1995,1996,1997,1998,1999,2002,2004,2016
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

#ifndef CASA_AIPSRC_H
#define CASA_AIPSRC_H

#include <casacore/casa/aips.h>
#include <algorithm>
#include <casacore/casa/Containers/Block.h>
#include <casacore/casa/Arrays/Vector.h>

#include <mutex>
#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Forward declarations
template <class T>
class AipsrcValue;
template <class T>
class AipsrcVector;
class Aipsrc;

// # Typedefs
typedef AipsrcValue<double> AipsrcDouble;
typedef AipsrcValue<int> AipsrcInt;
typedef AipsrcValue<bool> AipsrcBool;
typedef Aipsrc AipsrcString;
typedef AipsrcVector<double> AipsrcVDouble;
typedef AipsrcVector<int> AipsrcVInt;
typedef AipsrcVector<bool> AipsrcVBool;
typedef AipsrcVector<std::string> AipsrcVString;

// <summary> Class to read the casa general resource files </summary>

// <use visibility=export>

// <reviewed reviewer="wyoung" date="1996/11/25" tests="tAipsrc" demos="">
// </reviewed>

// <prerequisite>
//  <li> None
// </prerequisite>
//
// <etymology>
// A class for getting values from the casa resource files
// </etymology>
//
// <synopsis>
// The static Aipsrc class can get information from the casa resource files.
// It has the same functionality as getrc (c program used for Casacore
// installation scripts).<br>
// In addition it acts as a central clearing house between system and
// software by providing functionality to obtain Casacore system parameters
// (like AIPSPATH elements), and the possibility of storing system wide
// information provided by a class for reference by other classes. <br>
// The format of a line in a resource file is:
// <srcblock>
//	# Line starting with an # in column 1 is a comment (as is an empty line)
//	keyword:   value
//	keyword:   value
// </srcblock>
// The keyword (starting at first non-blank)
// consists in general of keyword fields separated by periods:
//<srcblock>
//	printer.ps.page
//	measures.precession.d_interval
// 	measures.nutation.d_interval
// </srcblock>
// and, by preference, in lower case (but
// search is case sensitive) with an <src>_</src> as word-parts separator. <br>
// The keyword and value are separated by a <src>:</src>. The value is the string
// from the first non-whitespace character after the separator to the end of
// the line. Interpretation of the string is in general the program's
// responsibility, but special <src>find()</src> calls (see below) exist to
// aid.<br>
// Any part of the keyword string can be replaced by a wildcard <src>*</src>
// to indicate all values with that structure (e.g.
// <src>*.d_interval</src> would indicate in the example above both the
// precession and the nutation <src>d_interval</src>.<br>
// A match between a keyword to be found and a keyword in the resource files
// will be the first match (taking wildcards into account) encountered in the
// search through the resource files.
// The resource files to be looked at can be defined in the environment
// variable CASARCFILES. If undefined, the resource files searched are (in the
// given order):
// <srcblock>
//   ~/.casarc
//   ~/.casa/rc
//   ~/.aipsrc
//   $AIPSROOT/.aipsrc
//   $AIPSHOST/aipsrc
//   $AIPSSITE/aipsrc
//   $AIPSARCH/aipsrc
// </srcblock>
// It is not an error for any of the aipsrc files to be absent or empty.
// However, it is an error if <em>HOME</em> has not been set:
// an exception will occur. AIPSPATH will in general be
// read from the global environment variables, but can, before any other
// <src>Aipsrc</src> related call, be set with the
// <src>setAipsPath()</src> call.<br>
// If AIPSPATH is not set in either way, it is set to the home directory.
// <p>
// The basic interaction with the class is with the static keyword match function
// <srcblock>bool Aipsrc::find(std::string &result, const std::string &keyword)
// </srcblock>
// A set of
// <srcblock>bool AipsrcValue::find(Type &result, const std::string &keyword, ...)
// </srcblock>
// are available to interpret the string value found.
// (see <linkto class="AipsrcValue">AipsrcValue</linkto>).<br>
// All the <src>find</src>
// functions have the ability to set a default if there is no match,
// while also unit conversion is possible.<br>
// The Bool return indicates if the keyword was found, and, in the case of the
// interpretative finds, if an 'important' format error was found (e.g.
// '+12a' will be accepted as a Double, with a result of '12', since the
// standard double conversion in <src>>></src> will produce this result.)
// <note role=caution> The search keyword (unlike the file keyword) has no
// wildcards. The real name should, of course, be looked for.</note>
// To aid in other places, the following (static) methods are available
// to get the requested information (derived from <src>HOME</src> and
// <src>AIPSPATH</src>, computer system information and/or aipsrc keywords):
//  <ul>
//   <li> const std::string &Aipsrc::aipsRoot()
//   <li> const std::string &Aipsrc::aipsArch()
//   <li> const std::string &Aipsrc::aipsSite()
//   <li> const std::string &Aipsrc::aipsHost()
//   <li> const std::string &Aipsrc::aipsHome()
//  </ul>
// Other, numeric, system information can be found in
// <linkto class=AipsrcValue>AipsrcValue</linkto>.<br>
//
// Given an AIPSPATH of
// <srcblock>/epp/aips++ sun4sol_gnu epping norma</srcblock>
// aipsSite will return
// <srcblock>/epp/aips++/sun4sol_gnu/epping</srcblock>.
//
// The basic find above reacts with the aipsrc files available. If regular
// access is necessary (e.g. a lot of routines have to check independently a
// certain integration time limit), keywords can be <em>registered</em> to
// enable:
// <ul>
//   <li> fast access with integer code, rather than string
//   <li> ability to set values from programs if no aipsrc information given
//		(a dynamic default)
//   <li> update the <src>$HOME/.aipsrc</src> keyword/value list with save()
// </ul>
// <note role=tip> The registered value is never equal to zero, hence a zero
// value can be used to check if registration is done. Also, registering the
// same keyword twice is safe, and will produce the same value.</note>
// When saving a keyword/value pair in <src>$HOME/.aipsrc</src>, the old
// version is saved in <src>$HOME/.aipsrc.old</src>, before the keyword/value
// pair is prepended to the file. A limited number of edits of the same keyword
// is preserved only (default 5, changeable with the
// <src>user.aipsrc.edit.keep</src> keyword.
// </synopsis>
//
// <example>
// <srcblock>
//  std::string printerPage;		// result of keyword find
//  if(!Aipsrc::find(printerPage, "printer.ps.page")) {	// look for keyword match
//    printerPage = "notSet";
//  };
// </srcblock>
// A more convenient way of accomplishing the same result is:
// <srcblock>
//    Aipsrc::find(printerPage, "printer.ps.page", "notSet");
// </srcblock>
// Here the final argument is the default to use if the keyword is not found
// at all.<br>
// If you often want to know, dynamically, the current 'printer.ps.page'
// value, you could do something like:
// <srcblock>
//	static uInt pp = Aipsrc::registerRC("printer.ps.page", "noSet");
//	std::string printerPage = Aipsrc::get(pp);
// // Processing, and maybe somewhere else:
//	Aipsrc::set(pp, "nowSet");
// // ...
//	printerPage = Aipsrc::get(pp);
// // and save it to the <src>$HOME/.aipsrc</src> list
//	Aipsrc::save(pp);
// </srcblock>
// </example>
//
// <motivation>
// Programs need a way to interact with the aipsrc files.
// </motivation>
//
// <thrown>
//    <li>AipsError if the environment variables HOME and/or AIPSPATH not set.
// </thrown>
//
// <todo asof="1997/08/07">
// </todo>

class Aipsrc {
 public:
  // # Constructors

  // # Destructor

  // # Copy assignment

  // # Member functions
  //  <thrown>
  //  <li> AipsError if HOME environment variable not set
  //  </thrown>
  //  The <src>find()</src> functions will, given a keyword, return the value
  //  with a matched keyword found in the files. If no match found the
  //  function will be false. The <src>findNoHome()</src> emulates the <src>-i</src>
  //  switch of getrc by bypassing the <src>~/.aipsrc</src> file.
  //  <group>
  static bool find(std::string &value, const std::string &keyword);
  static bool findNoHome(std::string &value, const std::string &keyword);
  // </group>

  // These finds check a (possible) value of the keyword against a list
  // of coded values provided, and return an index into the list (N if not
  // found). Matching is minimax, case insensitive. Always better to use
  // the one with default. return is false if no keyword or no match.
  // <group>
  static bool find(unsigned int &value, const std::string &keyword, int Nname,
                   const std::string tname[]);
  static bool find(unsigned int &value, const std::string &keyword,
                   const Vector<std::string> &tname);
  // </group>
  // This find usually saves you some lines of code, since you can supply the
  // default you want to use when no such keyword is defined.
  // If the return value is false, the keyword was not found and the default
  // was used.
  // <group>
  static bool find(std::string &value, const std::string &keyword,
                   const std::string &default_value);
  static bool findNoHome(std::string &value, const std::string &keyword,
                         const std::string &default_value);
  static bool find(unsigned int &value, const std::string &keyword, int Nname,
                   const std::string tname[], const std::string &default_value);
  static bool find(unsigned int &value, const std::string &keyword,
                   const Vector<std::string> &tname, const std::string &default_value);
  // </group>

  // Sets foundDir to the first /firstPart/lastPart path that it finds
  // present on the system, where /firstPart comes from, in order,
  // this list:
  //   contents of prepends
  //   + useStd ? (., aipsHome(), aipsRoot()) : ()
  //   + contents of appends
  static bool findDir(std::string &foundDir, const std::string &lastPart = "",
                      const Vector<std::string> &prepends = Vector<std::string>(),
                      const Vector<std::string> &appends = Vector<std::string>(),
                      bool useStds = true);

  // Functions to register keywords for later use in get() and set(). The
  // returned value is the index for get() and set().
  // <group>
  static unsigned int registerRC(const std::string &keyword, const std::string &default_value);
  static unsigned int registerRC(const std::string &keyword, int Nname, const std::string tname[],
                                 const std::string &default_value);
  static unsigned int registerRC(const std::string &keyword, const Vector<std::string> &tname,
                                 const std::string &default_value);
  // </group>

  // Gets are like find, but using registered integers rather than names.
  // <group>
  static const std::string &get(unsigned int keyword);
  // get for code
  static const unsigned int &get(unsigned int &code, unsigned int keyword);
  // </group>

  // Sets allow registered values to be set
  // <group>
  static void set(unsigned int keyword, const std::string &default_value);
  static void set(unsigned int keyword, int Nname, const std::string tname[],
                  const std::string &default_value);
  static void set(unsigned int keyword, const Vector<std::string> &tname,
                  const std::string &default_value);
  // </group>

  // Save a registered keyword value to <src>$HOME/.aipsrc</src>
  // <group>
  static void save(unsigned int keyword);
  static void save(unsigned int keyword, const std::string tname[]);
  static void save(unsigned int keyword, const Vector<std::string> &tname);
  // </group>

  // Set an AIPSPATH that should be used in stead of a global AIPSPATH.
  // This call should be made before any Aipsrc related call. The AIPSPATH
  // will have up to 4 fields (which can all be empty) giving the root, host,
  // site and arch directory that will be searched for possible
  // <src>[.]aipsrc</src> files.
  static void setAipsPath(const std::string &path = std::string());

  // Returns the appropriate Casacore or system variable values
  // <group>
  static const std::string &aipsRoot();
  static const std::string &aipsArch();
  static const std::string &aipsSite();
  static const std::string &aipsHost();
  // Returns: <src>~/aips++</src>
  static const std::string &aipsHome();
  // </group>

  // The <src>reRead()</src> function will reinitialise the static maps and read
  // the aipsrc files again. It could be useful in some interactive circumstances.
  // Note: Calling <src>reRead()</src> while using the static maps is not (thread-)safe.
  // (Getting it right is a lot of work, but why apply settings while processing?)
  // Note: casa_measures MeasTable.cc reads its <src>iau2000_reg</src> and
  // <src>iau2000a_reg</src> upon first uses. Those cached values are not re-read,
  // but only influence what <src>useIAU2000()</src> and <src>useIAU2000A()</src> return.
  //
  // <src>lastRead()</src> returns the time last reRead.
  // <group>
  static void reRead();
  static double lastRead();
  // </group>

  // The following functions return the full lists of available data. They could
  // be useful for debugging purposes.
  // <group>
  static const Block<std::string> &values();
  static const Block<std::string> &patterns();
  // </group>

  // The following <src>show()</src> function, useful for debugging, outputs
  // all keyword/value pairs found
  static void show(ostream &oStream);
  // Prints all info on cout
  static void show();
  // The following set is a general set of functions
  // <group>
  // Read aipsrc type files (without wildcards), and return the unique names
  // and values in the Vector arguments. The return value is number of names.
  static unsigned int genRestore(Vector<std::string> &namlst, Vector<std::string> &vallst,
                                 const std::string &fileList);
  // Save the names/values in file
  static void genSave(Vector<std::string> &namlst, Vector<std::string> &vallst,
                      const std::string &fnam);
  // Set (new or overwrite) keyword/value pair
  static void genSet(Vector<std::string> &namlst, Vector<std::string> &vallst,
                     const std::string &nam, const std::string &val);
  // Remove a keyword from list (false if not in list)
  static bool genUnSet(Vector<std::string> &namlst, Vector<std::string> &vallst,
                       const std::string &nam);
  // Get the value of a keyword
  static bool genGet(std::string &val, Vector<std::string> &namlst, Vector<std::string> &vallst,
                     const std::string &nam);
  // </group>

 protected:
  // Actual find function
  static bool find(std::string &value, const std::string &keyword, unsigned int start);
  // Actual find function to use during parse() without recursing into parse()
  static bool findNoParse(std::string &value, const std::string &keyword, unsigned int start);
  // The registration function
  static unsigned int registerRC(const std::string &keyword, std::vector<std::string> &nlst);
  // Actual saving
  static void save(const std::string keyword, const std::string val);

 private:
  // # Data
  //  Object to ensure safe multi-threaded lazy single initialization
  static std::once_flag theirCallOnceFlag;
  // Last time data was (re)read
  static double lastParse;
  // List of values belonging to keywords found
  static Block<std::string> keywordValue;
  // List of patterns deducted from names
  static Block<std::string> keywordPattern;
  // The start of the non-home values
  static unsigned int fileEnd;
  // The possibly set external AIPSPATH
  static std::string extAipsPath;
  // AIPSROOT
  static std::string root;
  // AIPSARCH
  static std::string arch;
  // AIPSSITE
  static std::string site;
  // AIPSHOST
  static std::string host;
  // AIPSHOME
  static std::string home;
  // HOME
  static std::string uhome;
  // Indicate above filled
  static bool filled;
  // String register list
  // <group>
  static std::vector<std::string> string_values_;
  static std::vector<std::string> string_names_;
  static std::vector<unsigned int> coded_values_;
  static std::vector<std::string> coded_names_;
  // </group>

  Aipsrc() = delete;
  ~Aipsrc() = delete;

  // # General member functions
  //  Read in the aipsrc files. Always called using theirCallOnce (except for reRead()).
  //  <group>
  static void parse();
  static void doParse(std::string &fileList);
  // </group>

  // The following parse function can be used for any list of files. It will
  // return the list of Patterns and values found, and the last keyword number
  // of first file in list.
  static unsigned int genParse(Block<std::string> &keywordPattern, Block<std::string> &keywordValue,
                               unsigned int &fileEnd, const std::string &fileList);

  // Locate the right keyword in the static maps
  static bool matchKeyword(unsigned int &where, const std::string &keyword, unsigned int start);
  // Fill in root, arch, site, host and home
  static void fillAips();
};

}  // namespace casacore

#endif
