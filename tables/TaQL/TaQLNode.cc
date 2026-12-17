// # TaQLNode.cc: Representation of entities in the TaQL parse tree
// # Copyright (C) 2005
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

// # Includes
#include <casacore/tables/TaQL/TaQLNode.h>
#include <casacore/tables/TaQL/TaQLNodeDer.h>
#include <casacore/tables/TaQL/TableGram.h>
#include <casacore/casa/IO/AipsIO.h>
#include <casacore/tables/Tables/TableError.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// Initialize the static getting the result from the parser.
TaQLNode TaQLNode::theirNode;
std::vector<TaQLNode*> TaQLNode::theirNodesCreated;
// Initialize the TaQL style.
TaQLStyle TaQLNode::theirStyle;
std::mutex TaQLNode::theirMutex;

TaQLNode TaQLNode::parse(const std::string& command) {
  // Add a newline if not present.
  std::string str(command);
  if (str.length() == 0 || str[str.length() - 1] != '\n') {
    str += '\n';
  }
  std::lock_guard<std::mutex> lock(theirMutex);
  // Reset to default TaQL style and no timings.
  theirStyle.reset();
  try {
    tableGramParseCommand(str);
  } catch (const TableGramError& x) {
    // Keep erroneous position and token in new exception
    clearNodesCreated();
    throw TableParseError(str + "  " + x.what(), x.pos(), x.token());
  } catch (const std::exception& x) {
    // Parse error, so delete all nodes and rethrow.
    clearNodesCreated();
    throw TableParseError(str + "  " + x.what());
  }
  TaQLNode node = theirNode;
  clearNodesCreated();
  return node;
}

void TaQLNode::clearNodesCreated() {
  for (unsigned int i = 0; i < theirNodesCreated.size(); ++i) {
    delete theirNodesCreated[i];
  }
  theirNodesCreated.resize(0);
  theirNode = TaQLNode();
}

void TaQLNode::save(AipsIO& aio) const {
  aio.putstart("TaQLNode", 1);
  saveNode(aio);
  aio.putend();
}

void TaQLNode::saveNode(AipsIO& aio) const {
  if (itsRep) {
    aio << nodeType();
    itsRep->save(aio);
  } else {
    aio << TaQLNode_Null;
  }
}

TaQLNode TaQLNode::restore(AipsIO& aio) {
  aio.getstart("TaQLNode");
  TaQLNode node = restoreNode(aio);
  aio.getend();
  return node;
}

TaQLNode TaQLNode::restoreNode(AipsIO& aio) {
  char nodeType;
  aio >> nodeType;
  switch (nodeType) {
    case TaQLNode_Null:
      return nullptr;
    case TaQLNode_Const:
      return TaQLConstNodeRep::restore(aio);
    case TaQLNode_Unary:
      return TaQLUnaryNodeRep::restore(aio);
    case TaQLNode_Binary:
      return TaQLBinaryNodeRep::restore(aio);
    case TaQLNode_Multi:
      return TaQLMultiNodeRep::restore(aio);
    case TaQLNode_Func:
      return TaQLFuncNodeRep::restore(aio);
    case TaQLNode_Range:
      return TaQLRangeNodeRep::restore(aio);
    case TaQLNode_Index:
      return TaQLIndexNodeRep::restore(aio);
    case TaQLNode_KeyCol:
      return TaQLKeyColNodeRep::restore(aio);
    case TaQLNode_Table:
      return TaQLTableNodeRep::restore(aio);
    case TaQLNode_Col:
      return TaQLColNodeRep::restore(aio);
    case TaQLNode_Columns:
      return TaQLColumnsNodeRep::restore(aio);
    case TaQLNode_Join:
      return TaQLJoinNodeRep::restore(aio);
    case TaQLNode_SortKey:
      return TaQLSortKeyNodeRep::restore(aio);
    case TaQLNode_Sort:
      return TaQLSortNodeRep::restore(aio);
    case TaQLNode_LimitOff:
      return TaQLLimitOffNodeRep::restore(aio);
    case TaQLNode_Giving:
      return TaQLGivingNodeRep::restore(aio);
    case TaQLNode_UpdExpr:
      return TaQLUpdExprNodeRep::restore(aio);
    case TaQLNode_Select:
      return TaQLSelectNodeRep::restore(aio);
    case TaQLNode_Update:
      return TaQLUpdateNodeRep::restore(aio);
    case TaQLNode_Insert:
      return TaQLInsertNodeRep::restore(aio);
    case TaQLNode_Delete:
      return TaQLDeleteNodeRep::restore(aio);
    case TaQLNode_Calc:
      return TaQLCalcNodeRep::restore(aio);
    case TaQLNode_CreTab:
      return TaQLCreTabNodeRep::restore(aio);
    case TaQLNode_ColSpec:
      return TaQLColSpecNodeRep::restore(aio);
    case TaQLNode_RecFld:
      return TaQLRecFldNodeRep::restore(aio);
    case TaQLNode_Unit:
      return TaQLUnitNodeRep::restore(aio);
    case TaQLNode_Regex:
      return TaQLRegexNodeRep::restore(aio);
    case TaQLNode_Count:
      return TaQLCountNodeRep::restore(aio);
    case TaQLNode_Groupby:
      return TaQLGroupNodeRep::restore(aio);
    case TaQLNode_AltTab:
      return TaQLAltTabNodeRep::restore(aio);
    case TaQLNode_AddCol:
      return TaQLAddColNodeRep::restore(aio);
    case TaQLNode_SetKey:
      return TaQLSetKeyNodeRep::restore(aio);
    case TaQLNode_RenDrop:
      return TaQLRenDropNodeRep::restore(aio);
    case TaQLNode_AddRow:
      return TaQLAddRowNodeRep::restore(aio);
    case TaQLNode_ConcTab:
      return TaQLConcTabNodeRep::restore(aio);
    case TaQLNode_Show:
      return TaQLShowNodeRep::restore(aio);
    case TaQLNode_CopyCol:
      return TaQLCopyColNodeRep::restore(aio);
    case TaQLNode_DropTab:
      return TaQLDropTabNodeRep::restore(aio);
    default:
      throw AipsError("TaQLNode::restoreNode - unknown node type");
  }
}

TaQLMultiNode TaQLNode::restoreMultiNode(AipsIO& aio) {
  char nodeType;
  aio >> nodeType;
  switch (nodeType) {
    case TaQLNode_Null:
      return nullptr;
    case TaQLNode_Multi:
      return TaQLMultiNodeRep::restore(aio);
    default:
      throw AipsError("TaQLNode::restoreMultiNode - unknown node type");
  }
}

TaQLConstNode::TaQLConstNode(TaQLConstNodeRep* rep) : TaQLNode(rep), itsNRep(rep) {}

void TaQLConstNode::setIsTableName() { itsNRep->setIsTableName(); }

const std::string& TaQLConstNode::getString() const { return itsNRep->getString(); }

TaQLRegexNode::TaQLRegexNode(TaQLRegexNodeRep* rep) : TaQLNode(rep), itsNRep(rep) {}

const std::string& TaQLRegexNode::getString() const { return itsNRep->itsValue; }

bool TaQLRegexNode::caseInsensitive() const { return itsNRep->itsCaseInsensitive; }

bool TaQLRegexNode::negate() const { return itsNRep->itsNegate; }

TaQLMultiNode::TaQLMultiNode() : TaQLNode(nullptr), itsNRep(nullptr) {}

TaQLMultiNode::TaQLMultiNode(bool isSetOrArray) : TaQLNode(new TaQLMultiNodeRep(isSetOrArray)) {
  itsNRep = (TaQLMultiNodeRep*)(TaQLNode::itsRep.get());
}

TaQLMultiNode::TaQLMultiNode(TaQLMultiNodeRep* rep) : TaQLNode(rep), itsNRep(rep) {}

void TaQLMultiNode::add(const TaQLNode& node) { itsNRep->add(node); }

void TaQLMultiNode::add(TaQLNodeRep* noderep) { itsNRep->add(TaQLNode(noderep)); }

void TaQLMultiNode::setIsSetOrArray() { itsNRep->setIsSetOrArray(); }

void TaQLMultiNode::setPPFix(const std::string& prefix, const std::string& postfix) {
  itsNRep->setPPFix(prefix, postfix);
}

void TaQLMultiNode::setSeparator(const std::string& sep) { itsNRep->setSeparator(sep); }
void TaQLMultiNode::setSeparator(unsigned int incr, const std::string& sep) {
  itsNRep->setSeparator(incr, sep);
}

TaQLQueryNode::TaQLQueryNode(TaQLQueryNodeRep* rep) : TaQLNode(rep), itsNRep(rep) {}

void TaQLQueryNode::setBrackets() { itsNRep->setBrackets(); }

void TaQLQueryNode::setNoExecute() { itsNRep->setNoExecute(); }

void TaQLQueryNode::setFromExecute() { itsNRep->setFromExecute(); }

}  // namespace casacore
