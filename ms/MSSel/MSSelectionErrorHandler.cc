// # MSSelectionErrorHandler.cc: Error handler for the MSSelection classes
// # Copyright (C) 1994,1995,1996,1997,2000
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

#include <casacore/ms/MSSel/MSSelectionErrorHandler.h>
#include <casacore/ms/MSSel/MSSelectionError.h>
#include <casacore/casa/Arrays/Vector.h>
#include <vector>
#include <string>

using namespace std;

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

MSSelectionErrorHandler::MSSelectionErrorHandler() : tokenList(), messageList() {}

MSSelectionErrorHandler::MSSelectionErrorHandler(const MSSelectionErrorHandler& that)
    : tokenList(), messageList() {
  operator=(that);
}

MSSelectionErrorHandler& MSSelectionErrorHandler::operator=(const MSSelectionErrorHandler& that) {
  if (this != &that) {
    tokenList = that.tokenList;
    messageList = that.messageList;
  }
  return *this;
}

MSSelectionErrorHandler::~MSSelectionErrorHandler() {}

void MSSelectionErrorHandler::reportError(const char* token, const std::string message) {
  if (token != NULL) tokenList.push_back(token);
  messageList.push_back(message);
}

std::string MSSelectionErrorHandler::constructMessage() {
  std::ostringstream Mesg;
  if (messageList.size() > 0) {
    Mesg << messageList[0];
    if (tokenList.size() > 0)
      for (unsigned int i = 0; i < tokenList.size(); i++) Mesg << tokenList[i] << " ";
    else
      for (unsigned int i = 1; i < messageList.size(); i++) Mesg << std::endl << messageList[i];
  }
  std::string casaMesg(Mesg.str());
  return casaMesg;
}

void MSSelectionErrorHandler::handleError(MSSelectionError& mssErrorType) {
  if (messageList.size() > 0) {
    std::string mesg(constructMessage());
    mssErrorType.addMessage(mesg);
    throw(mssErrorType);
    // LogIO logIO;
    // logIO << mssErrorType.getMesg() << LogIO::WARN;
  }
}

void MSSelectionErrorHandler::reset() {
  tokenList.resize(0);
  messageList.resize(0);
}

}  // namespace casacore
