// # Timer.cc: Timing facility
// # Copyright (C) 1993,1994,1995,1996,1999,2001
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

//  User time:
//    time cpu spends in user mode on behalf of the program.
//  System time:
//    time cpu spends in system mode on behalf of the program.
//  Real time:
//    what you get from a stop watch timer.

#include <casacore/casa/OS/Timer.h>
#include <casacore/casa/iostream.h>
#include <casacore/casa/iomanip.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

void Timer::mark() { real0 = times(&usage0); }

double Timer::real() const {
  clock_t real1;  // current time
  tms usage1;     // current tms structure
  real1 = times(&usage1);
  return ((double)(real1 - real0)) / ((double)sysconf(_SC_CLK_TCK));
}

double Timer::user() const {
  tms usage1;  // current tms structure
  times(&usage1);
  return ((double)(usage1.tms_utime - usage0.tms_utime)) / ((double)sysconf(_SC_CLK_TCK));
}

double Timer::system() const {
  tms usage1;  // current tms structure
  times(&usage1);
  return ((double)(usage1.tms_stime - usage0.tms_stime)) / ((double)sysconf(_SC_CLK_TCK));
}

double Timer::all() const {
  tms usage1;  // current tms structure
  times(&usage1);
  return ((double)((usage1.tms_utime - usage0.tms_utime) + (usage1.tms_stime - usage0.tms_stime))) /
         ((double)sysconf(_SC_CLK_TCK));
}

double Timer::user_usec() const {
  tms usage1;  // current tms structure
  times(&usage1);
  return 1000000.0 * ((double)(usage1.tms_utime - usage0.tms_utime)) /
         ((double)sysconf(_SC_CLK_TCK));
}

double Timer::system_usec() const {
  tms usage1;  // current tms structure
  times(&usage1);
  return 1000000.0 * ((double)(usage1.tms_stime - usage0.tms_stime)) /
         ((double)sysconf(_SC_CLK_TCK));
}

double Timer::all_usec() const {
  tms usage1;  // current tms structure
  times(&usage1);
  return 1000000.0 *
         ((double)((usage1.tms_utime - usage0.tms_utime) + (usage1.tms_stime - usage0.tms_stime))) /
         ((double)sysconf(_SC_CLK_TCK));
}

void Timer::show() const { show(cout); }

void Timer::show(const std::string& s) const { show(cout, s); }

void Timer::show(ostream& os) const {
  os << setw(11) << real() << " real " << setw(11) << user() << " user " << setw(11) << system()
     << " system" << endl;
}

void Timer::show(ostream& os, const std::string& s) const {
  os << s;
  show(os);
}

}  // namespace casacore
