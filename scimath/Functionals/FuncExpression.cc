// # FuncExpression.cc: An expression executable as function
// # Copyright (C) 2001,2002,2004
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
#include <casacore/scimath/Functionals/FuncExpression.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/Utilities/MUString.h>
#include <casacore/casa/Utilities/Regex.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/BasicSL/Constants.h>
#include <casacore/casa/BasicMath/Math.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Constructors
FuncExpression::FuncExpression()
    : exd(), error_p(), code_p(), rps_p(), const_p(), npar_p(0), ndim_p(0), exec_p() {
  initState();
}

FuncExpression::FuncExpression(const std::string &prog)
    : exd(), error_p(), code_p(), rps_p(), const_p(), npar_p(0), ndim_p(0), exec_p() {
  initState();
  if (!create(prog)) {
    throw(AipsError(std::string("Illegal program string in "
                           "FuncExpression ctor:\n") +
                    error_p));
  }
}

FuncExpression::FuncExpression(const FuncExpression &other)
    : exd(other.exd),
      error_p(other.error_p),
      code_p(other.code_p),
      rps_p(other.rps_p),
      const_p(other.const_p),
      npar_p(other.npar_p),
      ndim_p(other.ndim_p),
      exec_p() {
  initState();
}

FuncExpression &FuncExpression::operator=(const FuncExpression &other) {
  if (this != &other) {
    exd = other.exd;
    error_p = other.error_p;
    code_p = other.code_p;
    rps_p = other.rps_p;
    const_p = other.const_p;
    npar_p = other.npar_p;
    ndim_p = other.ndim_p;
    exec_p.resize(0);
    initState();
  }
  return *this;
}

// # Member functions
bool FuncExpression::create(const std::string &prog) {
  // Initialise program
  error_p = "";
  code_p.resize(0);
  rps_p.resize(0);
  initState();
  const_p.resize(0);
  MUString prg(prog);
  prg.skipBlank();
  while (!prg.eos()) {
    // Skip blank
    prg.skipBlank();
    // Compile a statement
    if (!compStmt(prg)) {
      code_p.resize(0);
      error_p += " at: \n'" + prg.get(0, prg.getPtr()) + "''" + prg.get() + "'";
      return false;
    }
  }
  return (setOp(exd.special()["FINISH"]));
}

bool FuncExpression::compStmt(MUString &prg) {
  /// Only expressions now
  return (compExpr(prg));
}

bool FuncExpression::compExpr(MUString &prg) {
  prg.skipBlank();
  std::string t;
  // Check unary
  t = prg.get().substr(0, 2);
  while (exd.unary1().find(t.substr(0, 1)) != exd.unary1().end() ||
         exd.unary2().find(t) != exd.unary2().end()) {
    if (exd.unary2().find(t) != exd.unary2().end()) {
      if (!setOp(exd.unary2().find(t)->second)) return false;
      prg.skipChar();
    } else {
      if (!setOp(exd.unary1().find(t.substr(0, 1))->second)) return false;
    }
    prg.skipChar();
    prg.skipBlank();
    t = prg.get().substr(0, 2);
  }
  if (!compTerm(prg)) return false;
  // Get binary
  prg.skipBlank();
  if (prg.testChar(':')) {
    prg.skipChar();
    if (!setOp(exd.special()[":"])) return false;
    if (!compExpr(prg)) return false;
    prg.skipBlank();
  }
  t = prg.get().substr(0, 2);
  while (!prg.eos() && (exd.binary1().find(t.substr(0, 1)) != exd.binary1().end() ||
                        exd.binary2().find(t) != exd.binary2().end())) {
    if (exd.binary2().find(t) != exd.binary2().end()) {
      if (!setOp(exd.binary2().find(t)->second)) return false;
      prg.skipChar();
    } else {
      if (!setOp(exd.binary1().find(t.substr(0, 1))->second)) return false;
    }
    prg.skipChar();
    if (!compExpr(prg)) return false;
    prg.skipBlank();
    t = prg.get().substr(0, 2);
  }
  return true;
}

bool FuncExpression::compTerm(MUString &prg) {
  prg.skipBlank();
  // Get a value
  if (prg.testChar('(')) {
    prg.skipChar();
    if (!setOp(exd.special()["("])) return false;
    prg.skipBlank();
    if (!compExpr(prg)) return false;
    prg.skipBlank();
    if (!prg.testChar(')')) {
      error_p = "Missing closing right parenthesis";
      return false;
    }
    prg.skipChar();
    if (!setOp(exd.special()[")"])) return false;
  } else if (prg.testAlpha()) {
    const Regex parrx("p[0-9]*$");
    const Regex argrx("x[0-9]*$");
    std::string t = prg.getAlphaNum();
    ToLowerCaseInPlace(t);
    MUString tmu(t);
    if (exd.function().find(t) != exd.function().end()) {
      if (!setOp(exd.function().find(t)->second)) return false;
      prg.skipBlank();
      if (prg.testChar('(')) {
        prg.skipChar();
        if (!compExpr(prg)) return false;
        prg.skipBlank();
        if (!prg.testChar(')')) {
          error_p = "No closing function paranethesis";
          return false;
        }
        prg.skipChar();
      }
      if (!setOp(exd.special()[")"])) return false;
    } else if (RegexMatches(t, parrx) || RegexMatches(t, argrx)) {
      tmu.skipChar();
      unsigned int n = tmu.getuInt();
      prg.skipBlank();
      if (prg.testChar('[')) {
        prg.skipChar();
        prg.skipBlank();
        unsigned int m = prg.getuInt();
        if (m == 0) {
          error_p = "Illegal index for argument or parameter";
          return false;
        }
        n += m - 1;
        prg.skipBlank();
        if (!prg.testChar(']')) {
          error_p = "Missing closing bracket";
          return false;
        }
        prg.skipChar();
      }
      FuncExprData::ExprOperator oper;
      if (RegexMatches(t, parrx)) {
        oper = exd.special()["PARAM"];
        if (n >= npar_p) npar_p = n + 1;
      } else {
        oper = exd.special()["ARG"];
        if (n >= ndim_p) ndim_p = n + 1;
      }
      oper.info = n;
      if (!setOp(oper)) return false;
    } else {
      error_p = std::string("Unknown function name ") + t;
      return false;
    }
  } else if (prg.testDouble()) {
    double d = prg.getDouble();
    FuncExprData::ExprOperator oper;
    oper = exd.special()["CONST"];
    oper.info = const_p.size();
    if (!setVal(d)) return false;
    if (!setCode(oper)) return false;
    if (prg.testChar('i')) {
      prg.skipChar();
      oper = exd.special()["TOIMAG"];
      if (!setCode(oper)) return false;
    }
  } else {
    error_p = "Missing value";
    return false;
  }
  return true;
}

bool FuncExpression::setOp(FuncExprData::ExprOperator &oper) {
  // Check the work stack for priorities
  while (rps_p.size() > state_p.rpslow) {
    // High new priority or equal and left-to-right: roll up stack
    if (oper.priority < rps_p.back().priority ||
        (oper.priority == rps_p.back().priority && oper.priority < FuncExprData::RTLPRI)) {
      if (!setCode(rps_p.back())) return false;
      // Are there enough values to operate upon?
      if (state_p.nval < rps_p.back().narg) {
        error_p = "Not enough operands for operator '";
        error_p += rps_p.back().name + "'";
        return false;
      }
      state_p.nval -= rps_p.back().nresult;
      rps_p.pop_back();
    } else
      break;
  }
  // Add the new code
  FuncExprData::ExprOperator gotoit;
  switch (oper.special) {
    case FuncExprData::SAVENV: {
      oper.state = state_p;
      state_p.nval = 0;
      state_p.rpslow = rps_p.size() + 1;
      state_p.argcnt = 0;
      rps_p.push_back(oper);
      if (oper.code == FuncExprData::CONDEX) {
        if (!setCode(exd.special()["GOTOF"])) return false;
        code_p.back().state = state_p;
        state_p.pcptr = static_cast<unsigned int>(code_p.end() - code_p.begin());
      }
    } break;
    case FuncExprData::FINAL: {
      switch (oper.code) {
        case FuncExprData::CONDEX2: {
          if (rps_p.size() != state_p.rpslow || state_p.rpslow < 1) {
            error_p = "':' not expected";
            return false;
          }
          if (rps_p[state_p.rpslow - 1].code != FuncExprData::CONDEX) {
            error_p = "No '?' belonging to a ':' found";
            return false;
          }
          if (state_p.nval != 1) {
            error_p = "No value between '?' and ':'";
            return false;
          }
          state_p.rpslow = rps_p[state_p.rpslow - 1].state.rpslow;
          rps_p.pop_back();
          code_p[state_p.pcptr - 1].info =
              static_cast<unsigned int>(code_p.end() - code_p.begin()) + 1;
          if (!setCode(exd.special()["GOTO"])) return false;
          code_p.back().state = state_p;
          code_p.back().state.pcptr = code_p[state_p.pcptr - 1].state.pcptr;
          state_p.pcptr = static_cast<unsigned int>(code_p.end() - code_p.begin());
          if (!setOp(exd.binary1()["CONDEX3"])) return false;
        } break;
        case FuncExprData::COMMA: {
          if (rps_p.size() != state_p.rpslow || state_p.rpslow < 1 ||
              rps_p[state_p.rpslow - 1].category != FuncExprData::FUNC) {
            error_p = "Parameter comma separator not expected";
            return false;
          }
          rps_p[state_p.rpslow - 1].state.argcnt += state_p.nval;
          state_p.nval = 0;
        } break;
        case FuncExprData::FINISH: {
          if (rps_p.size() != state_p.rpslow || state_p.rpslow != 0 || state_p.nval != 1) {
            error_p = "Unexpected EOS";
            return false;
          }
        } break;
        case FuncExprData::RPAREN: {
          if (rps_p.size() != state_p.rpslow || state_p.rpslow < 1) {
            error_p = "Right parenthesis not expected";
            return false;
          }
          if (rps_p[state_p.rpslow - 1].code == FuncExprData::LPAREN) {
            if (state_p.nval != 1) {
              error_p = "No value between ()";
              return false;
            }
            state_p.nval += rps_p[state_p.rpslow - 1].state.nval;
            state_p.rpslow = rps_p[state_p.rpslow - 1].state.rpslow;
            rps_p.pop_back();
          } else if (rps_p[state_p.rpslow - 1].category == FuncExprData::FUNC) {
            if (state_p.nval > 1) {
              error_p = "Incorrect value stack for function evaluation";
              return false;
            }
            rps_p[state_p.rpslow - 1].state.argcnt += state_p.nval;
            if (rps_p[state_p.rpslow - 1].state.argcnt < rps_p[state_p.rpslow - 1].narg ||
                rps_p[state_p.rpslow - 1].state.argcnt > rps_p[state_p.rpslow - 1].nmaxarg) {
              error_p = "Incorrect number of arguments in function";
              return false;
            }
            if (!setCode(rps_p[state_p.rpslow - 1])) return false;
            state_p.nval = rps_p.back().state.nval + rps_p.back().nresult;
            state_p.rpslow = rps_p.back().state.rpslow;
            state_p.argcnt = 0;
            rps_p.pop_back();
          } else {
            error_p = "Right parenthesis not expected";
            return false;
          }
        } break;
        default:
          error_p = "Unexpected final code";
          return false;
      }
    } break;
    default:
      rps_p.push_back(oper);
      break;
  }
  return true;
}

bool FuncExpression::setVal(const double &val) {
  const_p.push_back(val);
  ++state_p.nval;
  return true;
}

bool FuncExpression::setCode(const FuncExprData::ExprOperator &oper) {
  code_p.push_back(oper);
  if (oper.code == FuncExprData::CONDEX3) {
    code_p[state_p.pcptr - 1].info = static_cast<unsigned int>(code_p.end() - code_p.begin()) - 1;
    state_p.pcptr = code_p[state_p.pcptr - 1].state.pcptr;
  }
  if (code_p.back().special == FuncExprData::GOTOPC) {
    code_p.back().state.pcptr = state_p.pcptr;
    state_p.pcptr = code_p.size() - 1;
  }
  return true;
}

void FuncExpression::initState() {
  state_p.rpslow = 0;
  state_p.nval = 0;
  state_p.argcnt = 0;
  state_p.pcptr = 0;
  npar_p = 0;
  ndim_p = 0;
}

const vector<FuncExprData::ExprOperator> &FuncExpression::getCode() const { return code_p; }

bool FuncExpression::exec(double &res) const {
  error_p = "";
  res = double(0);
  exec_p.resize(0);
  vector<double>::const_iterator constp = const_p.begin();
  for (vector<FuncExprData::ExprOperator>::const_iterator pos = code_p.begin(); pos != code_p.end();
       pos++) {
    switch (pos->category) {
      case FuncExprData::UNA1:
      case FuncExprData::UNA2: {
        switch (pos->code) {
          case FuncExprData::UNAMIN:
            exec_p.back() = -exec_p.back();
          case FuncExprData::UNAPLUS:
            break;
          default:
            error_p = std::string("Unknown execution code '") + pos->name + "': programming error";
            break;
        }
        break;
      }

      case FuncExprData::BIN1:
      case FuncExprData::BIN2: {
        double t(0);
        if (pos->narg == 2) {
          t = exec_p.back();
          exec_p.pop_back();
        }
        switch (pos->code) {
          case FuncExprData::POW:
            exec_p.back() = pow(exec_p.back(), t);
            break;
          case FuncExprData::GTE:
            exec_p.back() = exec_p.back() >= t ? double(1) : double(0);
            break;
          case FuncExprData::LTE:
            exec_p.back() = exec_p.back() <= t ? double(1) : double(0);
            break;
          case FuncExprData::EQ:
            exec_p.back() = exec_p.back() == t ? double(1) : double(0);
            break;
          case FuncExprData::NEQ:
            exec_p.back() = exec_p.back() != t ? double(1) : double(0);
            break;
          case FuncExprData::OR:
            exec_p.back() = (exec_p.back() != double(0) || t != double(0)) ? double(1) : double(0);
            break;
          case FuncExprData::AND:
            exec_p.back() = (t * exec_p.back() != double(0)) ? double(1) : double(0);
            break;
          case FuncExprData::ADD:
            exec_p.back() += t;
            break;
          case FuncExprData::SUB:
            exec_p.back() -= t;
            break;
          case FuncExprData::MUL:
            exec_p.back() *= t;
            break;
          case FuncExprData::DIV:
            exec_p.back() /= t;
            break;
          case FuncExprData::CONDEX3:
            exec_p.back() = t;
            break;
          default:
            error_p = std::string("Unknown execution code '") + pos->name + "': programming error";
            break;
        }
        break;
      }

      case FuncExprData::SPEC: {
        switch (pos->code) {
          case FuncExprData::CONST:
            exec_p.push_back(constp[pos->info]);
            break;
          case FuncExprData::TOIMAG:
            break;
          case FuncExprData::NOP:
            break;
          case FuncExprData::GOTO:
            pos += pos->info - (static_cast<unsigned int>(pos - code_p.begin()) + 1);
            break;
          case FuncExprData::GOTOF:
            if (!exec_p.back()) {
              pos += pos->info - (static_cast<unsigned int>(pos - code_p.begin()) + 1);
            }
            break;
          case FuncExprData::GOTOT:
            if (exec_p.back()) {
              pos += pos->info - (static_cast<unsigned int>(pos - code_p.begin()) + 1);
            }
            break;
          default:
            error_p = std::string("Unknown execution code '") + pos->name + "': programming error";
            break;
        }
        break;
      }

      case FuncExprData::FUNC: {
        switch (pos->code) {
          case FuncExprData::SIN:
            exec_p.back() = sin(exec_p.back());
            break;
          case FuncExprData::COS:
            exec_p.back() = cos(exec_p.back());
            break;
          case FuncExprData::ATAN:
            if (pos->state.argcnt == 1) {
              exec_p.back() = atan(exec_p.back());
              break;
            }
            CASACORE_FALLTHROUGH;
          case FuncExprData::ATAN2: {
            double t(exec_p.back());
            exec_p.pop_back();
            exec_p.back() = atan2(exec_p.back(), t);
            break;
          }
          case FuncExprData::ASIN:
            exec_p.back() = asin(exec_p.back());
            break;
          case FuncExprData::ACOS:
            exec_p.back() = acos(exec_p.back());
            break;
          case FuncExprData::EXP:
            exec_p.back() = exp(exec_p.back());
            break;
          case FuncExprData::EXP2:
            exec_p.back() = exp(exec_p.back() * M_LN2);
            break;
          case FuncExprData::EXP10:
            exec_p.back() = exp(exec_p.back() * M_LN10);
            break;
          case FuncExprData::LOG:
            exec_p.back() = log(exec_p.back());
            break;
          case FuncExprData::LOG2:
            exec_p.back() = log(exec_p.back()) / M_LN2;
            break;
          case FuncExprData::LOG10:
            exec_p.back() = log10(exec_p.back());
            break;
          case FuncExprData::ERF:
            exec_p.back() = ::erf(exec_p.back());
            break;
          case FuncExprData::ERFC:
            exec_p.back() = ::erfc(exec_p.back());
            break;
          case FuncExprData::PI: {
            if (pos->state.argcnt == 0)
              exec_p.push_back(M_PI);
            else
              exec_p.back() *= M_PI;
            break;
          }
          case FuncExprData::EE: {
            if (pos->state.argcnt == 0)
              exec_p.push_back(M_E);
            else
              exec_p.back() *= M_E;
            break;
          }
          case FuncExprData::ABS:
            exec_p.back() = abs(exec_p.back());
            break;
          case FuncExprData::FLOOR:
            exec_p.back() = floor(exec_p.back());
            break;
          case FuncExprData::CEIL:
            exec_p.back() = ceil(exec_p.back());
            break;
          case FuncExprData::ROUND:
            exec_p.back() = floor(exec_p.back() + double(0.5));
            break;
          case FuncExprData::INT:
            if (exec_p.back() < 0)
              exec_p.back() = floor(exec_p.back());
            else
              exec_p.back() = ceil(exec_p.back());
            break;
          case FuncExprData::FRACT:
            if (exec_p.back() < 0)
              exec_p.back() -= ceil(exec_p.back());
            else
              exec_p.back() -= floor(exec_p.back());
            break;
          case FuncExprData::SQRT:
            exec_p.back() = sqrt(exec_p.back());
            break;
          case FuncExprData::REAL:
            break;
          case FuncExprData::IMAG:
            exec_p.back() = double(0);
            break;
          case FuncExprData::AMPL:
            break;
          case FuncExprData::PHASE:
            exec_p.back() = double(0);
            break;
          default:
            error_p = std::string("Unknown execution code '") + pos->name + "': programming error";
            break;
        }
        break;
      }

      default:
        error_p = std::string("Unknown execution code '") + pos->name + "': programming error";
        break;
    }
    if (!error_p.empty()) break;
  }
  if (exec_p.size() != 1 && error_p.empty()) error_p = "No value returned";
  if (error_p.empty()) {
    res = exec_p.back();
    return true;
  }
  return false;
}

void FuncExpression::print(ostream &os) const {
  for (vector<FuncExprData::ExprOperator>::const_iterator pos = code_p.begin(); pos != code_p.end();
       pos++)
    exd.print(os, *pos);
}

// # Global functions
ostream &operator<<(ostream &os, const FuncExpression &ed) {
  ed.print(os);
  return os;
}

}  // namespace casacore
