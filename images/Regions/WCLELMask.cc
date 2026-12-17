// # WCLELMask.cc: Class to define a mask as a LEL expression
// # Copyright (C) 2000,2001,2003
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

#include <casacore/images/Regions/WCLELMask.h>
#include <casacore/images/Images/ImageExprParse.h>
#include <casacore/images/Images/ImageExpr.h>
#include <casacore/lattices/LRegions/LCLELMask.h>
#include <casacore/lattices/LEL/LatticeExpr.h>
#include <casacore/lattices/LEL/LELLattCoordBase.h>
#include <casacore/tables/Tables/TableRecord.h>
#include <casacore/casa/IO/ArrayIO.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Exceptions/Error.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

WCLELMask::WCLELMask() : itsImageExpr(nullptr), itsLattExpr(nullptr), itsLattNode(nullptr) {}

WCLELMask::WCLELMask(const std::string& command)
    : itsCommand(command), itsImageExpr(nullptr), itsLattExpr(nullptr), itsLattNode(nullptr) {
  processCommand();
}

WCLELMask::WCLELMask(const char* command)
    : itsCommand(command), itsImageExpr(nullptr), itsLattExpr(nullptr), itsLattNode(nullptr) {
  processCommand();
}

WCLELMask::WCLELMask(const ImageExpr<bool>& expr)
    : itsImageExpr(nullptr), itsLattExpr(nullptr), itsLattNode(nullptr) {
  itsImageExpr = new ImageExpr<bool>(expr);
  const CoordinateSystem& cSys = itsImageExpr->coordinates();
  unsigned int naxes = itsImageExpr->ndim();
  for (unsigned int i = 0; i < naxes; i++) {
    addAxisDesc(makeAxisDesc(cSys, i));
  }
}

WCLELMask::WCLELMask(const LatticeExpr<bool>& expr)
    : itsImageExpr(nullptr), itsLattExpr(nullptr), itsLattNode(nullptr) {
  itsLattExpr = new LatticeExpr<bool>(expr);
}

WCLELMask::WCLELMask(const LatticeExprNode& expr)
    : itsImageExpr(nullptr), itsLattExpr(nullptr), itsLattNode(nullptr) {
  init(expr);
}

WCLELMask::WCLELMask(const WCLELMask& that)
    : WCRegion(), itsImageExpr(nullptr), itsLattExpr(nullptr), itsLattNode(nullptr) {
  operator=(that);
}

WCLELMask::~WCLELMask() {
  delete itsImageExpr;
  delete itsLattExpr;
  delete itsLattNode;
}

void WCLELMask::processCommand() {
  try {
    LatticeExprNode expr = ImageExprParse::command(itsCommand);
    init(expr);
  } catch (std::exception& x) {
    throw AipsError(std::string(x.what()) + "\n  Error in creating WCLELMask");
  }
}

void WCLELMask::init(const LatticeExprNode& expr) {
  // Get the shape and CoordinateSystem of the expression
  const IPosition shapeOut = expr.shape();
  const LELAttribute& attr = expr.getAttribute();
  const LELLattCoordBase& lattCoord = attr.coordinates().coordinates();
  if (!lattCoord.hasCoordinates()) {
    // No coordinates, so it is a lattice expression.
    if (expr.shape().nelements() == 0) {
      // Shape is unknown, so keep it as a plain expression.
      itsLattNode = new LatticeExprNode(expr);
    } else {
      // Turn it into a proper lattice type.
      itsLattExpr = new LatticeExpr<bool>(expr);
    }
  } else {
    // Coordinates are known, so make it a proper Image type.
    itsImageExpr = new ImageExpr<bool>(expr, itsCommand);
    const CoordinateSystem& cSys = itsImageExpr->coordinates();
    unsigned int naxes = itsImageExpr->ndim();
    for (unsigned int i = 0; i < naxes; i++) {
      addAxisDesc(makeAxisDesc(cSys, i));
    }
  }
}

WCLELMask& WCLELMask::operator=(const WCLELMask& that) {
  if (this != &that) {
    WCRegion::operator=(that);
    delete itsImageExpr;
    itsImageExpr = nullptr;
    delete itsLattExpr;
    itsLattExpr = nullptr;
    delete itsLattNode;
    itsLattNode = nullptr;
    itsCommand = that.itsCommand;
    if (that.itsImageExpr != nullptr) {
      itsImageExpr = new ImageExpr<bool>(*that.itsImageExpr);
    }
    if (that.itsLattExpr != nullptr) {
      itsLattExpr = new LatticeExpr<bool>(*that.itsLattExpr);
    }
    if (that.itsLattNode != nullptr) {
      itsLattNode = new LatticeExprNode(*that.itsLattNode);
    }
  }
  return *this;
}

bool WCLELMask::operator==(const WCRegion& that) const {
  // Type check
  if (type() != that.type()) return false;
  // Base class
  if (!WCRegion::operator==(that)) return false;
  // Cast
  const WCLELMask& That = dynamic_cast<const WCLELMask&>(that);
  // Check private data
  if (itsCommand != That.itsCommand) return false;
  if (itsCommand.empty()) {
    if (itsImageExpr != That.itsImageExpr) return false;
    if (itsLattExpr != That.itsLattExpr) return false;
    if (itsLattNode != That.itsLattNode) return false;
  }
  return true;
}

WCRegion* WCLELMask::cloneRegion() const { return new WCLELMask(*this); }

unsigned int WCLELMask::ndim() const {
  if (itsLattExpr != nullptr) {
    return itsLattExpr->ndim();
  }
  if (itsImageExpr != nullptr) {
    return itsImageExpr->ndim();
  }
  return 0;
}

TableRecord WCLELMask::toRecord(const std::string&) const {
  // Create record
  TableRecord rec;
  defineRecordFields(rec, className());
  rec.define("expr", itsCommand);
  return rec;
}

WCLELMask* WCLELMask::fromRecord(const TableRecord& rec, const std::string&) {
  // Get the expression.
  std::string command = rec.asString("expr");
  return new WCLELMask(command);
}

bool WCLELMask::canExtend() const { return false; }

LCRegion* WCLELMask::toLCRegion(const CoordinateSystem& cSys, const IPosition& latticeShape) const {
  if (itsImageExpr != nullptr) {
    return WCRegion::toLCRegion(cSys, latticeShape);
  }
  if (itsLattNode != nullptr) {
    return new LCLELMask(LatticeExpr<bool>(*itsLattNode, latticeShape));
  }
  if (!latticeShape.isEqual(itsLattExpr->shape())) {
    throw AipsError(
        "WCLELMask::toLCRegion - "
        "shapes of mask (lattice) expression and image mismatch");
  }
  return new LCLELMask(*itsLattExpr);
}

LCRegion* WCLELMask::doToLCRegion(const CoordinateSystem&, const IPosition& latticeShape,
                                  const IPosition& pixelAxesMap, const IPosition& outOrder) const {
  AlwaysAssert(itsImageExpr != nullptr, AipsError);
  const unsigned int naxes = pixelAxesMap.nelements();
  const IPosition& shape = itsImageExpr->shape();
  AlwaysAssert(naxes == shape.nelements(), AipsError);
  for (unsigned int i = 1; i < naxes; i++) {
    if (outOrder(i) <= outOrder(i - 1) || pixelAxesMap(i) <= pixelAxesMap(i - 1)) {
      throw AipsError(
          "WCLELMask::toLCRegion - "
          "the order of the mask axes cannot be changed");
    }
  }
  for (unsigned int i = 0; i < naxes; i++) {
    if (shape(i) != latticeShape(pixelAxesMap(i))) {
      throw AipsError(
          "WCLELMask::toLCRegion - "
          "axes lengths of mask expression and image mismatch");
    }
  }
  return new LCLELMask(itsImageExpr->expression());
}

std::string WCLELMask::className() { return "WCLELMask"; }

std::string WCLELMask::type() const { return className(); }

}  // namespace casacore
