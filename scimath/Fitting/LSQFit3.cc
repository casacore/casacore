// # LSQFit3.cc: Basic class for leastr squares fitting -- Record from/to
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
#include <casacore/scimath/Fitting/LSQFit.h>
#include <casacore/casa/Arrays/IPosition.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/Containers/RecordFieldId.h>
#include <casacore/casa/Containers/RecordInterface.h>
#include <casacore/casa/IO/AipsIO.h>
#include <casacore/casa/Exceptions/Error.h>

#include <algorithm>
#include <climits>
#include <cstdint>
#include <string>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

static bool constraintCounts(std::uint64_t nun, std::uint64_t ncon, unsigned int &required,
                             std::uint64_t &legacy) {
  const auto count = nun * ncon;
  if (count > UINT_MAX) return false;
  required = count;
  legacy = (nun + ncon) * ncon;
  return true;
}

// Constants
const std::string LSQFit::recid = std::string("recid");
const std::string LSQFit::state = std::string("state");
const std::string LSQFit::nun = std::string("nun");
const std::string LSQFit::ncon = std::string("ncon");
const std::string LSQFit::prec = std::string("prec");
const std::string LSQFit::startnon = std::string("startnon");
const std::string LSQFit::nonlin = std::string("nonlin");
const std::string LSQFit::rank = std::string("rank");
const std::string LSQFit::nnc = std::string("nnc");
const std::string LSQFit::piv = std::string("piv");
const std::string LSQFit::constr = std::string("constr");
const std::string LSQFit::known = std::string("known");
const std::string LSQFit::errors = std::string("error");
const std::string LSQFit::sol = std::string("sol");
const std::string LSQFit::lar = std::string("lar");
const std::string LSQFit::wsol = std::string("wsol");
const std::string LSQFit::wcov = std::string("wcov");
const std::string LSQFit::nceq = std::string("nceq");
const std::string LSQFit::nar = std::string("nar");

bool LSQFit::toRecord(std::string &error, RecordInterface &out) const {
  out.define(RecordFieldId(recid), ident());
  out.define(RecordFieldId(state), static_cast<int>(state_p));
  out.define(RecordFieldId(nun), static_cast<int>(nun_p));
  out.define(RecordFieldId(ncon), static_cast<int>(ncon_p));
  out.define(RecordFieldId(prec), prec_p);
  out.define(RecordFieldId(startnon), startnon_p);
  out.define(RecordFieldId(nonlin), nonlin_p);
  out.define(RecordFieldId(rank), static_cast<int>(r_p));
  out.define(RecordFieldId(nnc), static_cast<int>(nnc_p));
  if (!norm_p->toRecord(error, out)) return false;
  if (piv_p && !LSQMatrix::putCArray(error, out, piv, n_p, piv_p)) return false;
  if (constr_p && !LSQMatrix::putCArray(error, out, constr, nun_p * ncon_p, constr_p)) return false;
  if (!constr_p && out.isDefined(constr)) out.define(constr, Vector<double>());
  if (known_p && !LSQMatrix::putCArray(error, out, known, n_p, known_p)) return false;
  if (error_p && !LSQMatrix::putCArray(error, out, errors, N_ErrorField, error_p)) return false;
  if (sol_p && !LSQMatrix::putCArray(error, out, sol, n_p, sol_p)) return false;
  if (lar_p && !LSQMatrix::putCArray(error, out, lar, n_p * n_p, lar_p)) return false;
  if (wsol_p && !LSQMatrix::putCArray(error, out, wsol, n_p, wsol_p)) return false;
  if (wcov_p && !LSQMatrix::putCArray(error, out, wcov, n_p * n_p, wcov_p)) return false;
  if (nceq_p) {
    Record rnceq;
    if (!nceq_p->toRecord(error, rnceq)) return false;
    out.defineRecord(RecordFieldId(nceq), rnceq);
  }
  if (nar_p) {
    Record rnar;
    if (!nar_p->toRecord(error, rnar)) return false;
    out.defineRecord(RecordFieldId(nar), rnar);
  }
  return true;
}

bool LSQFit::fromRecord(std::string &error, const RecordInterface &in) {
  if (in.isDefined(recid) && in.type(in.idToNumber(RecordFieldId(recid))) == TpString &&
      in.isDefined(state) && in.type(in.idToNumber(RecordFieldId(state))) == TpInt &&
      in.isDefined(nun) && in.type(in.idToNumber(RecordFieldId(nun))) == TpInt &&
      in.isDefined(ncon) && in.type(in.idToNumber(RecordFieldId(ncon))) == TpInt &&
      in.isDefined(prec) && in.type(in.idToNumber(RecordFieldId(prec))) == TpDouble &&
      in.isDefined(startnon) && in.type(in.idToNumber(RecordFieldId(startnon))) == TpDouble &&
      in.isDefined(nonlin) && in.type(in.idToNumber(RecordFieldId(nonlin))) == TpDouble &&
      in.isDefined(rank) && in.type(in.idToNumber(RecordFieldId(rank))) == TpInt &&
      in.isDefined(nnc) && in.type(in.idToNumber(RecordFieldId(nnc))) == TpInt) {
    std::string rrecid;
    in.get(RecordFieldId(recid), rrecid);
    if (rrecid != ident()) {
      error += "Unknown record identity " + rrecid + " for fitting record";
      return false;
    }
    int rnun;
    int rncon;
    in.get(RecordFieldId(nun), rnun);
    in.get(RecordFieldId(ncon), rncon);
    unsigned int required;
    std::uint64_t legacy;
    if (rnun < 0 || rncon < 0 || !constraintCounts(rnun, rncon, required, legacy)) {
      error += "Invalid fitting record constraint dimensions";
      return false;
    }
    set(static_cast<unsigned int>(rnun), static_cast<unsigned int>(rncon));
    in.get(RecordFieldId(prec), prec_p);
    in.get(RecordFieldId(startnon), startnon_p);
    in.get(RecordFieldId(nonlin), nonlin_p);
    int tmp;
    in.get(RecordFieldId(rank), tmp);
    r_p = tmp;
    in.get(RecordFieldId(state), tmp);
    state_p = tmp;
    in.get(RecordFieldId(nnc), tmp);
    state_p = tmp;
    if (!norm_p->fromRecord(error, in)) return false;
    if (in.isDefined(piv) && !LSQMatrix::getCArray(error, in, piv, n_p, piv_p)) return false;
    if (in.isDefined(constr)) {
      if (in.dataType(constr) != TpArrayDouble) {
        error += "Field constr of the fitting record is not a double array";
        return false;
      }
      const auto &coef = in.asArrayDouble(constr);
      if (coef.nelements() != required && coef.nelements() != legacy) {
        error += "Fitting record has " + std::to_string(coef.nelements()) +
                 " constraint coefficients, " + std::to_string(required) + " needed";
        return false;
      }
      std::copy_n(coef.begin(), required, constr_p);
    }
    if (in.isDefined(known) && !LSQMatrix::getCArray(error, in, known, n_p, known_p)) return false;
    if (in.isDefined(errors) && !LSQMatrix::getCArray(error, in, errors, N_ErrorField, error_p))
      return false;
    if (in.isDefined(sol) && !LSQMatrix::getCArray(error, in, sol, n_p, sol_p)) return false;
    if (in.isDefined(lar) && !LSQMatrix::getCArray(error, in, lar, 0, lar_p)) return false;
    if (in.isDefined(wsol) && !LSQMatrix::getCArray(error, in, wsol, n_p, wsol_p)) return false;
    if (in.isDefined(wcov) && !LSQMatrix::getCArray(error, in, wcov, 0, wcov_p)) return false;
    if (in.isDefined(nceq)) {
      if (!nceq_p) nceq_p = new LSQMatrix;
      if (!nceq_p->fromRecord(error, in.asRecord(RecordFieldId(nceq)))) {
        return false;
      }
    }
    if (in.isDefined(nar)) {
      if (!nar_p) nar_p = new LSQFit;
      if (!nar_p->fromRecord(error, in.asRecord(RecordFieldId(nar)))) {
        return false;
      }
    }
  } else {
    error += "Incorrect fields for fitting record";
    return false;
  }

  return true;
}

const std::string &LSQFit::ident() const {
  static std::string myid = "lfit";
  return myid;
}

void LSQFit::toAipsIO(AipsIO &out) const {
  out.putstart(ident(), 1);
  out << state_p << nun_p << ncon_p;
  out << prec_p << startnon_p << nonlin_p << r_p << nnc_p;
  if (norm_p) {
    out << true;
    norm_p->toAipsIO(out);
  } else {
    out << false;
  }
  LSQMatrix::putCArray(out, n_p, piv_p);
  LSQMatrix::putCArray(out, nun_p * ncon_p, constr_p);
  LSQMatrix::putCArray(out, n_p, known_p);
  LSQMatrix::putCArray(out, N_ErrorField, error_p);
  LSQMatrix::putCArray(out, n_p, sol_p);
  LSQMatrix::putCArray(out, n_p * n_p, lar_p);
  LSQMatrix::putCArray(out, n_p, wsol_p);
  LSQMatrix::putCArray(out, n_p * n_p, wcov_p);
  LSQMatrix::putCArray(out, n_p, piv_p);
  if (nceq_p) {
    out << true;
    nceq_p->toAipsIO(out);
  } else {
    out << false;
  }
  if (nar_p) {
    out << true;
    nar_p->toAipsIO(out);
  } else {
    out << false;
  }
  out.putend();
}

void LSQFit::fromAipsIO(AipsIO &in) {
  bool flag;
  in.getstart(ident());
  unsigned int savedState, unknowns, constraints, required;
  std::uint64_t legacy;
  in >> savedState >> unknowns >> constraints;
  if (!constraintCounts(unknowns, constraints, required, legacy))
    throw AipsError("LSQFit::fromAipsIO: constraint count exceeds 32 bits");
  set(unknowns, constraints);
  in >> prec_p >> startnon_p >> nonlin_p >> r_p >> nnc_p;
  in >> flag;
  if (flag) {
    if (!norm_p) norm_p = new LSQMatrix;
    norm_p->fromAipsIO(in);
  }
  LSQMatrix::getCArray(in, n_p, piv_p);
  in >> flag;
  if (flag) {
    unsigned int len;
    in >> len;
    if (len != required && len != legacy)
      throw AipsError("LSQFit::fromAipsIO: " + std::to_string(len) + " constraint coefficients" +
                      " in stream, " + std::to_string(required) + " expected");
    in.get(required, constr_p);
    double discard;
    for (std::uint64_t i = required; i < len; ++i) in >> discard;
  }
  LSQMatrix::getCArray(in, n_p, known_p);
  LSQMatrix::getCArray(in, N_ErrorField, error_p);
  LSQMatrix::getCArray(in, n_p, sol_p);
  LSQMatrix::getCArray(in, n_p * n_p, lar_p);
  LSQMatrix::getCArray(in, n_p, wsol_p);
  LSQMatrix::getCArray(in, n_p * n_p, wcov_p);
  LSQMatrix::getCArray(in, n_p, piv_p);
  in >> flag;
  if (flag) {
    if (!nceq_p) nceq_p = new LSQMatrix;
    nceq_p->fromAipsIO(in);
  }
  in >> flag;
  if (flag) {
    if (!nar_p) nar_p = new LSQFit;
    nar_p->fromAipsIO(in);
  }
  in.getend();
}

}  // namespace casacore
