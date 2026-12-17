// # tExprGroupArray.cc: Test program for the grouping aggregate array functions
// # Copyright (C) 2013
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

#include <casacore/casa/Containers/Record.h>
#include <casacore/tables/TaQL/ExprNode.h>
#include <casacore/tables/TaQL/ExprNodeSet.h>
#include <casacore/tables/TaQL/ExprAggrNodeArray.h>
#include <casacore/tables/TaQL/ExprGroupAggrFunc.h>
#include <casacore/tables/TaQL/ExprGroupAggrFuncArray.h>
#include <casacore/tables/TaQL/RecordExpr.h>
#include <casacore/tables/TaQL/TableExprIdAggr.h>
#include <casacore/casa/Arrays/Cube.h>
#include <casacore/casa/Arrays/Matrix.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Arrays/MatrixIter.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/Arrays/ArrayPartMath.h>
#include <casacore/casa/Arrays/ArrayLogical.h>
#include <casacore/casa/IO/ArrayIO.h>
#include <casacore/casa/Arrays/ArrayUtil.h>
#include <casacore/casa/BasicSL/Constants.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/iostream.h>
#include <vector>
#include <string>

#include <casacore/casa/namespace.h>
// <summary>
// Test program for class TableExprAggrNodeArray.
// </summary>

// Keeps track if errors occurred.
bool foundError = false;

#define checkFailure(STR, EXPR)                                     \
  {                                                                 \
    bool failed = false;                                            \
    try {                                                           \
      TableExprNode n(EXPR);                                        \
    } catch (std::exception&) {                                     \
      failed = true;                                                \
    }                                                               \
    if (!failed) {                                                  \
      cout << STR << ": was expected to fail, but did not" << endl; \
    }                                                               \
  }

void checkLazy(const TableExprNode& expr, const std::vector<Record>& recs,
               const Array<bool>& expVal, const std::string& str) {
  cout << "Test Bool " << str << endl;
  // Get the aggregation node.
  TableExprAggrNodeArray& aggr = const_cast<TableExprAggrNodeArray&>(
      dynamic_cast<const TableExprAggrNodeArray&>(*expr.getRep().get()));
  TableExprGroupExprId funcid(nullptr);
  for (unsigned int i = 0; i < recs.size(); ++i) {
    TableExprId id(recs[i]);
    funcid.apply(id);
  }
  funcid.finish();
  std::shared_ptr<TableExprGroupFuncBase> func = aggr.makeGroupAggrFunc();
  MArray<bool> val = func->getArrayBool(*funcid.getIds());
  if (!allEQ(val.array(), expVal)) {
    foundError = true;
    cout << str << ": found value " << val.array() << "; expected " << expVal << endl;
  }
}

void checkLazy(const TableExprNode& expr, const std::vector<Record>& recs,
               const Array<int64_t>& expVal, const std::string& str) {
  cout << "Test Int " << str << endl;
  // Get the aggregation node.
  TableExprAggrNodeArray& aggr = const_cast<TableExprAggrNodeArray&>(
      dynamic_cast<const TableExprAggrNodeArray&>(*expr.getRep().get()));
  TableExprGroupExprId funcid(nullptr);
  for (unsigned int i = 0; i < recs.size(); ++i) {
    TableExprId id(recs[i]);
    funcid.apply(id);
  }
  funcid.finish();
  std::vector<std::shared_ptr<TableExprGroupFuncSet>> funcSets;
  funcSets.push_back(std::shared_ptr<TableExprGroupFuncSet>(new TableExprGroupFuncSet()));
  std::shared_ptr<TableExprGroupFuncBase> func = aggr.makeGroupAggrFunc();
  funcSets[0]->add(func);
  MArray<int64_t> val = func->getArrayInt(*funcid.getIds());
  if (!allEQ(val.array(), expVal)) {
    foundError = true;
    cout << str << ": found value " << val.array() << "; expected " << expVal << endl;
  }
  std::vector<std::shared_ptr<std::vector<TableExprId>>> ids(1, funcid.getIds());
  std::shared_ptr<TableExprGroupResult> groupResult(new TableExprGroupResult(funcSets, ids));
  TableExprIdAggr aid(groupResult);
  aid.setRownr(0);
  MArray<int64_t> val2 = aggr.getArrayInt(aid);
  if (!allEQ(val2.array(), expVal)) {
    foundError = true;
    cout << str << ": found value " << val2.array() << "; expected " << expVal << endl;
  }
}

void checkLazy(const TableExprNode& expr, const std::vector<Record>& recs,
               const Array<double>& expVal, const std::string& str) {
  cout << "Test Double " << str << endl;
  // Get the aggregation node.
  TableExprAggrNodeArray& aggr = const_cast<TableExprAggrNodeArray&>(
      dynamic_cast<const TableExprAggrNodeArray&>(*expr.getRep().get()));
  TableExprGroupExprId funcid(nullptr);
  for (unsigned int i = 0; i < recs.size(); ++i) {
    TableExprId id(recs[i]);
    funcid.apply(id);
  }
  funcid.finish();
  std::shared_ptr<TableExprGroupFuncBase> func = aggr.makeGroupAggrFunc();
  MArray<double> val = func->getArrayDouble(*funcid.getIds());
  if (!allNear(val.array(), expVal, 1.e-10)) {
    foundError = true;
    cout << str << ": found value " << val.array() << "; expected " << expVal << endl;
  }
}

void checkLazy(const TableExprNode& expr, const std::vector<Record>& recs,
               const Array<DComplex>& expVal, const std::string& str) {
  cout << "Test DComplex " << str << endl;
  // Get the aggregation node.
  TableExprAggrNodeArray& aggr = const_cast<TableExprAggrNodeArray&>(
      dynamic_cast<const TableExprAggrNodeArray&>(*expr.getRep().get()));
  TableExprGroupExprId funcid(nullptr);
  for (unsigned int i = 0; i < recs.size(); ++i) {
    TableExprId id(recs[i]);
    funcid.apply(id);
  }
  funcid.finish();
  std::shared_ptr<TableExprGroupFuncBase> func = aggr.makeGroupAggrFunc();
  MArray<DComplex> val = func->getArrayDComplex(*funcid.getIds());
  if (!allNear(val.array(), expVal, 1.e-10)) {
    foundError = true;
    cout << str << ": found value " << val.array() << "; expected " << expVal << endl;
  }
}

void checkHist(const TableExprNode& expr, const std::vector<Record>& recs,
               const Array<int64_t>& expVal) {
  cout << "Test Double ghist " << endl;
  // Get the aggregation node.
  TableExprAggrNodeArray& aggr = const_cast<TableExprAggrNodeArray&>(
      dynamic_cast<const TableExprAggrNodeArray&>(*expr.getRep().get()));
  std::shared_ptr<TableExprGroupFuncBase> func = aggr.makeGroupAggrFunc();
  for (unsigned int i = 0; i < recs.size(); ++i) {
    TableExprId id(recs[i]);
    func->apply(id);
  }
  func->finish();
  MArray<int64_t> val = func->getArrayInt(std::vector<TableExprId>());
  if (!allEQ(val.array(), expVal)) {
    foundError = true;
    cout << "ghist: found value " << val.array() << "; expected " << expVal << endl;
  }
}

void doBoolArr() {
  // Define an Array with values.
  Cube<bool> arr(2, 3, 4);
  arr = false;
  arr(0, 1, 3) = true;
  arr(0, 2, 2) = true;
  // Define records containing equal parts of the array.
  std::vector<Record> recs(arr.shape()[2]);
  MatrixIterator<bool> iter(arr);
  int i = 0;
  while (!iter.pastEnd()) {
    recs[i++].define("fld", iter.matrix());
    iter.next();
  }
  // Form the expression node from the record field.
  TableExprNode expr = makeRecordExpr(recs[0], "fld");
  checkLazy(TableExprNode::newFunctionNode(TableExprFuncNode::gaggrFUNC, expr), recs, arr, "gaggr");
}

void doIntArr() {
  // Define an Array with values.
  Cube<int64_t> arr(20, 30, 40);
  indgen(arr);
  // Define records containing equal parts of the array.
  std::vector<Record> recs(arr.shape()[2]);
  MatrixIterator<int64_t> iter(arr);
  int i = 0;
  while (!iter.pastEnd()) {
    recs[i++].define("fld", iter.matrix());
    iter.next();
  }
  // Form the expression node from the record field.
  TableExprNode expr = makeRecordExpr(recs[0], "fld");
  checkLazy(TableExprNode::newFunctionNode(TableExprFuncNode::gaggrFUNC, expr), recs, arr, "gaggr");
}

void doDoubleArr() {
  // Define an Array with values.
  Cube<double> arr(5, 3, 1);
  indgen(arr, 10., 2.);
  // Define records containing equal parts of the array.
  std::vector<Record> recs(arr.shape()[2]);
  MatrixIterator<double> iter(arr);
  int i = 0;
  while (!iter.pastEnd()) {
    recs[i++].define("fld", iter.matrix());
    iter.next();
  }
  // Form the expression node from the record field.
  TableExprNode expr = makeRecordExpr(recs[0], "fld");
  checkLazy(TableExprNode::newFunctionNode(TableExprFuncNode::gaggrFUNC, expr), recs, arr, "gaggr");
  // Do a test of the histogram function (8 bins between 12 and 36).
  Vector<int64_t> hist(10, 0);
  for (unsigned int i = 0; i < arr.size(); ++i) {
    double v = arr.data()[i];
    if (v < 12) {
      hist[0]++;
    } else if (v > 36) {
      hist[9]++;
    } else {
      hist[1 + int((v - 12) / 3)]++;
    }
  }
  TableExprNodeSet set;
  set.add(TableExprNodeSetElem(expr));
  set.add(TableExprNodeSetElem(8));
  set.add(TableExprNodeSetElem(12.));
  set.add(TableExprNodeSetElem(36.));
  checkHist(TableExprNode::newFunctionNode(TableExprFuncNode::ghistFUNC, set, TableExprInfo()),
            recs, hist);
}

void doDComplexArr() {
  // Define an Array with values.
  Cube<DComplex> arr(5, 3, 8);
  indgen(arr, DComplex(0.1, -0.3), DComplex(-1.3, 3.5));
  // Define records containing equal parts of the array.
  std::vector<Record> recs(arr.shape()[2]);
  MatrixIterator<DComplex> iter(arr);
  int i = 0;
  while (!iter.pastEnd()) {
    recs[i++].define("fld", iter.matrix());
    iter.next();
  }
  // Form the expression node from the record field.
  TableExprNode expr = makeRecordExpr(recs[0], "fld");
  checkLazy(TableExprNode::newFunctionNode(TableExprFuncNode::gaggrFUNC, expr), recs, arr, "gaggr");
}

int main() {
  try {
    doBoolArr();
    doIntArr();
    doDoubleArr();
    doDComplexArr();
  } catch (std::exception& x) {
    cout << "Unexpected exception: " << x.what() << endl;
    return 1;
  } catch (...) {
    cout << "Unexpected unknown exception" << endl;
    return 1;
  }
  if (foundError) {
    cout << "Some unexpected results were found" << endl;
    return 1;
  }
  cout << "OK" << endl;
  return 0;
}
