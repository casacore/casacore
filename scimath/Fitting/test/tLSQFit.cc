// # tLSQFit.cc -- test LSQFit
// # Copyright (C) 1999-2002,2004-2006,2008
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
#include <casacore/casa/aips.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/scimath/Fitting/LSQFit.h>
#include <casacore/casa/BasicSL/Constants.h>
#include <casacore/casa/BasicSL/Complex.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/OS/Timer.h>
#include <casacore/casa/BasicMath/Random.h>
#include <casacore/casa/IO/MemoryIO.h>
#include <casacore/casa/IO/AipsIO.h>
#include <casacore/casa/iostream.h>

#include <casacore/casa/namespace.h>
double Y(const double x, const double y = 3e-15) { return (abs(x) < y) ? 0 : x; }

float Y(const float x, const double y = 3e-15) { return (abs(x) < y) ? 0 : x; }

DComplex Y(const DComplex x, const double y = 4e-15) {
  return DComplex(Y(real(x), y), Y(imag(x), y));
}

Complex Y(const Complex x, const double y = 4e-15) { return Complex(Y(real(x), y), Y(imag(x), y)); }

void showdt(const LSQFit &lsq) {
  unsigned int nun, np, ncon, ner, rank;
  double *norm, *known, *constr, *err, *sEq, *sol;
  unsigned int *piv;
  double prec, nonlin;
  lsq.debugIt(nun, np, ncon, ner, rank, norm, known, constr, err, piv, sEq, sol, prec, nonlin);
  cout << "nun, np, ncon, ner, rank: " << nun << ", " << np << ", " << ncon << ", " << ner << ", "
       << rank << endl;
  cout << "collinearity, factor-1: " << prec << ", " << nonlin << endl;

  cout << "Norm";
  if (norm) {
    int i00 = 0;
    for (unsigned int i = 0; i < nun; ++i) {
      if (i == 0)
        cout << "-";
      else
        cout << "    -";
      cout << i;
      for (unsigned int i0 = i; i0 < nun; ++i0) {
        cout << ": " << Y(norm[i00]);
        ++i00;
      }
      cout << endl;
    }
  } else
    cout << "-0: --";
  cout << endl;

  cout << "Known";
  if (known) {
    for (unsigned int i2 = 0; i2 < np; i2++) {
      cout << ": " << Y(known[i2]);
    }
  } else
    cout << ": --";
  cout << endl;

  cout << "Constraint";
  if (constr) {
    int i00 = 0;
    for (unsigned int i = 0; i < ncon; ++i) {
      if (i == 0)
        cout << "-";
      else
        cout << "          -";
      cout << i;
      for (unsigned int i0 = 0; i0 < nun; ++i0) {
        cout << ": " << Y(constr[i00]);
        ++i00;
      }
      cout << endl;
    }
  } else
    cout << "-0: --";
  cout << endl;

  cout << "Error";
  if (err) {
    for (unsigned int i1 = 0; i1 < ner; ++i1) {
      cout << ": " << Y(err[i1]);
    }
  } else
    cout << ": --";
  cout << endl;

  cout << "Pivot";
  if (piv) {
    for (unsigned int i3 = 0; i3 < np; ++i3) {
      cout << ": " << piv[i3];
    }
  } else
    cout << ": --";
  cout << endl;

  cout << "Invert";
  if (sEq) {
    int i00 = 0;
    for (unsigned int i = 0; i < np; ++i) {
      if (i == 0)
        cout << "-";
      else
        cout << "      -";
      cout << i;
      for (unsigned int i0 = i; i0 < np; ++i0) {
        cout << ": " << Y(sEq[i00]);
        ++i00;
      }
      cout << endl;
    }
  } else
    cout << "-0: --";
  cout << endl;

  cout << "Sol";
  if (sol) {
    for (unsigned int i2 = 0; i2 < np; i2++) {
      cout << ": " << Y(sol[i2]);
    }
  } else
    cout << ": --";
  cout << endl;

  cout << "---------------------------------------------------" << endl;
}

int main() {
  const unsigned int N = 3;    // # unknowns
  const unsigned int N1 = 14;  // # unknowns
  const unsigned int M = 6;    // # knowns
  // Data to be used
  Complex csol[2 * N1];
  double mu, me, sol[4 * N1];

  Complex cce[M][N] = {{Complex(1, 0), Complex(1, 0), Complex(1, 0)},
                       {Complex(1, 0), Complex(0, -1), Complex(2, 0)},
                       {Complex(1, 0), Complex(-2, 0), Complex(0, 2)},
                       {Complex(1, 0), Complex(1, 0), Complex(1, 0)},
                       {Complex(1, 0), Complex(0, -1), Complex(2, 0)},
                       {Complex(1, 0), Complex(-2, 0), Complex(0, 2)}};
  Complex cob[M] = {Complex(6, 4), Complex(3, 8), Complex(-15, 9),
                    Complex(6, 4), Complex(3, 8), Complex(-15, 9)};
  DComplex dcce[M][N] = {{DComplex(1, 0), DComplex(1, 0), DComplex(1, 0)},
                         {DComplex(1, 0), DComplex(0, -1), DComplex(2, 0)},
                         {DComplex(1, 0), DComplex(-2, 0), DComplex(0, 2)},
                         {DComplex(1, 0), DComplex(1, 0), DComplex(1, 0)},
                         {DComplex(1, 0), DComplex(0, -1), DComplex(2, 0)},
                         {DComplex(1, 0), DComplex(-2, 0), DComplex(0, 2)}};
  DComplex dcob[M] = {DComplex(6, 4), DComplex(3, 8), DComplex(-15, 9),
                      DComplex(6, 4), DComplex(3, 8), DComplex(-15, 9)};
  Complex *cceit;
  DComplex *dcceit;
  float wt[M] = {1, 5, 2, 7, 3, 4};
  double ceq[2 * N][2 * N];
  Complex cceq[N][N];
  DComplex dcceq[N][N];
  double *ceqit;
  Complex *cceqit;
  DComplex *dcceqit;

  double val12[512];
  float val12f[512];
  for (unsigned int j = 0; j < 512; j++) val12f[j] = val12[j] = 1 + 2 * j;
  double val1a[6], sol1[6], sd1, mu1, err1[6];
  float val1fa[6], sol1f[6], err1f[6], sdf, muf;
  double *val1 = val1a;
  float *val1f = val1fa;
  double cv1[6][6];
  float cv1f[6][6];
  unsigned int nr1;

  try {
    cout << "Test LSQFit" << endl;
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 6 unknowns --- ctor --------" << endl;
    LSQFit lsq5(6);
    for (int j0 = 0; j0 < 511; j0++) {
      val1[0] = 1;
      for (unsigned int j1 = 1; j1 < 6; j1++) val1[j1] = val1[j1 - 1] * j0;
      lsq5.makeNorm(val1, 1.0, val12[j0]);
    }
    val1[0] = 1;
    for (unsigned int j1 = 1; j1 < 6; j1++) val1[j1] = val1[j1 - 1] * 511;
    lsq5.makeNorm(val1, 1.0, val12[511]);
    cout << "Invert = " << lsq5.invert(nr1);
    cout << ", rank=" << nr1 << endl;
    lsq5.solve(sol1);
    sd1 = lsq5.getSD();
    mu1 = lsq5.getWeightedSD();
    for (unsigned int i = 0; i < 6; i++) {
      cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
           << Y(mu1, 1e-5) << endl;
    }
    cout << "Chi2: " << Y(lsq5.getChi(), 1e-5) << endl;
    lsq5.getErrors(err1);
    cout << "Errors: ";
    for (unsigned int i = 0; i < 6; i++) {
      if (i != 0) cout << ", ";
      cout << Y(err1[i], 1e-5);
    }
    cout << endl;
    lsq5.getCovariance(&cv1[0][0]);
    for (unsigned int i5 = 0; i5 < 6; i5++) {
      cout << "Cov(" << i5 << ")";
      for (unsigned int i6 = 0; i6 < 6; i6++) {
        cout << ": " << Y(cv1[i5][i6], 1e-12);
      }
      cout << endl;
    }
    cout << "Float: " << endl;
    lsq5.solve(sol1f);
    sdf = lsq5.getSD();
    muf = lsq5.getWeightedSD();
    for (unsigned int i = 0; i < 6; i++) {
      cout << "Sol" << i << ": " << Y(sol1f[i], 1e-12) << ", " << Y(sdf, 0.0006) << ", "
           << Y(muf, 0.0006) << endl;
    }
    lsq5.getErrors(err1f);
    cout << "Errors: ";
    for (unsigned int i = 0; i < 6; i++) {
      if (i != 0) cout << ", ";
      cout << Y(err1f[i], 0.00015);
    }
    cout << endl;
    lsq5.getCovariance(&cv1f[0][0]);
    for (unsigned int i5 = 0; i5 < 6; i5++) {
      cout << "Cov(" << i5 << ")";
      for (unsigned int i6 = 0; i6 < 6; i6++) {
        cout << ": " << Y(cv1f[i5][i6], 1e-12);
      }
      cout << endl;
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 6 unknowns --- float -------" << endl;
    {
      LSQFit lsq5(6);
      for (int j0 = 0; j0 < 511; j0++) {
        val1f[0] = 1;
        for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * j0;
        lsq5.makeNorm(val1f, 1.0f, val12f[j0]);
      }
      val1f[0] = 1;
      for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * 511;
      lsq5.makeNorm(val1f, 1.0f, val12f[511]);
      cout << "Invert = " << lsq5.invert(nr1);
      cout << ", rank=" << nr1 << endl;
      lsq5.solve(sol1);
      sd1 = lsq5.getSD();
      mu1 = lsq5.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 6 unknowns --- float ---  record ----" << endl;
    {
      LSQFit lsq5(6);
      for (int j0 = 0; j0 < 511; j0++) {
        val1f[0] = 1;
        for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * j0;
        lsq5.makeNorm(val1f, 1.0f, val12f[j0]);
      }
      val1f[0] = 1;
      for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * 511;
      lsq5.makeNorm(val1f, 1.0f, val12f[511]);
      Record lrec1;
      Record lrec2;
      String error;
      cout << "Record: " << lsq5.toRecord(error, lrec1);
      cout << ", Error: " << error << endl;
      cout << "Invert = " << lsq5.invert(nr1);
      cout << ", rank=" << nr1 << endl;
      lsq5.solve(sol1);
      cout << "Record: " << lsq5.toRecord(error, lrec2);
      cout << ", Error: " << error << endl;
      sd1 = lsq5.getSD();
      mu1 = lsq5.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
      LSQFit lsq6;
      cout << "From record: " << lsq6.fromRecord(error, lrec1);
      cout << ", Error: " << error << endl;
      cout << "Invert = " << lsq6.invert(nr1);
      cout << ", rank=" << nr1 << endl;
      lsq6.solve(sol1);
      sd1 = lsq6.getSD();
      mu1 = lsq6.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
      cout << "From record: " << lsq6.fromRecord(error, lrec1);
      cout << ", Error: " << error << endl;
      sd1 = lsq6.getSD();
      mu1 = lsq6.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
    }
    cout << "---------------------------------------------------" << endl;
    cout << "Record round trip after invert ---" << endl;
    {
      LSQFit fit(4);
      double ce[4];
      for (unsigned int r = 0; r < 5; r++) {
        for (unsigned int i = 0; i < 4; i++) ce[i] = (r == i) ? 2.0 : 0.5;
        fit.makeNorm(&ce[0], 1.0, 1.0 + r);
      }
      unsigned int rank;
      fit.invert(rank);
      Record rec1;
      Record rec2;
      String error;
      LSQFit restored;
      bool ok = fit.toRecord(error, rec1) && restored.fromRecord(error, rec1) &&
                restored.toRecord(error, rec2);
      int state1, state2, nnc1, nnc2;
      rec1.get(RecordFieldId("state"), state1);
      rec2.get(RecordFieldId("state"), state2);
      rec1.get(RecordFieldId("nnc"), nnc1);
      rec2.get(RecordFieldId("nnc"), nnc2);
      cout << "ok: " << ok << "; state: " << state1 << " -> " << state2 << "; nnc: " << nnc1
           << " -> " << nnc2 << endl;
    }
    cout << "---------------------------------------------------" << endl;
    cout << "Restore after getCovariance, and from a record without piv ---" << endl;
    {
      double ce[3][2] = {{1, 0}, {1, 1}, {1, 1}};
      double obs[3] = {1, 3, 3};
      LSQFit fit(2);
      for (unsigned int r = 0; r < 3; r++) fit.makeNorm(&ce[r][0], 1.0, obs[r]);
      unsigned int rank;
      fit.invert(rank);
      Record rec;
      String error;
      fit.toRecord(error, rec);
      double cov[4];
      fit.getCovariance(cov);
      double sol[2];
      fit.solve(sol);
      auto mio = std::make_shared<MemoryIO>();
      AipsIO aio(mio);
      fit.toAipsIO(aio);
      aio.setpos(0);
      LSQFit fromAio;
      fromAio.fromAipsIO(aio);
      double solAio[2];
      fromAio.solve(solAio);
      rec.removeField("piv");
      LSQFit fromRec;
      fromRec.fromRecord(error, rec);
      bool inv = fromRec.invert(rank);
      double solRec[2];
      fromRec.solve(solRec);
      cout << "Sol: " << Y(sol[0], 1e-12) << ", " << Y(sol[1], 1e-12)
           << "; AipsIO: " << Y(solAio[0], 1e-12) << ", " << Y(solAio[1], 1e-12)
           << "; no piv: invert " << inv << ", " << Y(solRec[0], 1e-12) << ", "
           << Y(solRec[1], 1e-12) << endl;
    }
    cout << "---------------------------------------------------" << endl;
    cout << "Restore after getCovariance, invert, solve; after solveLoop; other nceq ---" << endl;
    {
      double ce[3][2] = {{1, 0}, {1, 1}, {1, 1}};
      double obs[3] = {1, 3, 3};
      LSQFit fit(2);
      for (unsigned int r = 0; r < 3; r++) fit.makeNorm(&ce[r][0], 1.0, obs[r]);
      unsigned int rank;
      fit.invert(rank);
      double cov[4];
      fit.getCovariance(cov);
      Record rec;
      String error;
      fit.toRecord(error, rec);
      auto mio = std::make_shared<MemoryIO>();
      AipsIO aio(mio);
      fit.toAipsIO(aio);
      aio.setpos(0);
      LSQFit fromRec;
      LSQFit fromAio;
      fromRec.fromRecord(error, rec);
      fromAio.fromAipsIO(aio);
      double solRec[2];
      double solAio[2];
      fromRec.invert(rank);
      fromRec.solve(solRec);
      fromAio.invert(rank);
      fromAio.solve(solAio);
      double ceN[4][2] = {{1, 0}, {1, 1}, {1, 1}, {1, 2}};
      double obsN[4] = {1, 3, 2.9, 5.2};
      LSQFit loop(2);
      for (unsigned int r = 0; r < 4; r++) loop.makeNorm(&ceN[r][0], 1.0, obsN[r]);
      double solLoop[2] = {0, 0};
      for (unsigned int i = 0; i < 10 && !loop.isReady(); i++) loop.solveLoop(rank, solLoop);
      Record loopRec;
      loop.toRecord(error, loopRec);
      auto loopMio = std::make_shared<MemoryIO>();
      AipsIO loopAio(loopMio);
      loop.toAipsIO(loopAio);
      loopAio.setpos(0);
      LSQFit loopFromRec;
      LSQFit loopFromAio;
      loopFromRec.fromRecord(error, loopRec);
      loopFromAio.fromAipsIO(loopAio);
      Record smallRec;
      LSQFit one(1);
      double ce1 = 1;
      one.makeNorm(&ce1, 1.0, 1.0);
      one.invert(rank);
      one.toRecord(error, smallRec);
      Record badRec(rec);
      badRec.defineRecord(RecordFieldId("nceq"), smallRec.asRecord(RecordFieldId("nceq")));
      Record zeroNncRec(rec);
      zeroNncRec.define(RecordFieldId("nnc"), 0);
      LSQFit fromBad;
      LSQFit fromZeroNnc;
      bool badOk = fromBad.fromRecord(error, badRec);
      bool zeroOk = fromZeroNnc.fromRecord(error, zeroNncRec);
      Record badAgain;
      fromBad.toRecord(error, badAgain);
      bool badKeptNceq = badAgain.isDefined("nceq");
      double solBad[2];
      double solZero[2];
      fromBad.invert(rank);
      fromBad.solve(solBad);
      fromZeroNnc.invert(rank);
      fromZeroNnc.solve(solZero);
      cout << "record: " << Y(solRec[0], 1e-12) << ", " << Y(solRec[1], 1e-12)
           << "; AipsIO: " << Y(solAio[0], 1e-12) << ", " << Y(solAio[1], 1e-12) << endl;
      cout << "solveLoop sd: " << Y(loop.getSD(), 1e-9)
           << "; record: " << Y(loopFromRec.getSD(), 1e-9)
           << "; AipsIO: " << Y(loopFromAio.getSD(), 1e-9) << endl;
      cout << "nceq of another size: " << badOk << ", kept " << badKeptNceq << ", "
           << Y(solBad[0], 1e-12) << ", " << Y(solBad[1], 1e-12) << "; nnc 0: " << zeroOk << ", "
           << Y(solZero[0], 1e-12) << ", " << Y(solZero[1], 1e-12) << endl;
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Restore a constrained fit from a record without sol ---" << endl;
    {
      double ce0[2] = {1, 0};
      double ce1[2] = {0, 1};
      double con[2] = {1, -1};
      LSQFit fit(2, 1);
      fit.setConstraint(0, &con[0], 0.0);
      fit.makeNorm(&ce0[0], 1.0, 1.0);
      fit.makeNorm(&ce1[0], 1.0, 3.0);
      unsigned int rank;
      fit.invert(rank);
      Record rec;
      String error;
      fit.toRecord(error, rec);
      rec.removeField("sol");
      LSQFit restored;
      bool ok = restored.fromRecord(error, rec);
      Record again;
      restored.toRecord(error, again);
      int state1, state2;
      rec.get(RecordFieldId("state"), state1);
      again.get(RecordFieldId("state"), state2);
      cout << "restore " << ok << "; state: " << state1 << " -> " << state2
           << "; nceq kept: " << again.isDefined("nceq") << endl;
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 6 unknowns --- float ---  aipsio ----" << endl;
    {
      LSQFit lsq5(6);
      for (int j0 = 0; j0 < 511; j0++) {
        val1f[0] = 1;
        for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * j0;
        lsq5.makeNorm(val1f, 1.0f, val12f[j0]);
      }
      val1f[0] = 1;
      for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * 511;
      lsq5.makeNorm(val1f, 1.0f, val12f[511]);
      AipsIO aio(std::make_shared<MemoryIO>());
      lsq5.toAipsIO(aio);
      LSQFit lsq6;
      aio.setpos(0);
      lsq6.fromAipsIO(aio);
      cout << "Invert = " << lsq6.invert(nr1);
      cout << ", rank=" << nr1 << endl;
      lsq6.solve(sol1);
      sd1 = lsq6.getSD();
      mu1 = lsq6.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
      aio.setpos(0);
      lsq6.fromAipsIO(aio);
      cout << "Invert = " << lsq6.invert(nr1);
      cout << ", rank=" << nr1 << endl;
      lsq6.solve(sol1);
      sd1 = lsq6.getSD();
      mu1 = lsq6.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 6 unknowns --- float --- merged ---" << endl;
    {
      LSQFit lsq5(6);
      LSQFit lsq5a(6);
      for (int j0 = 0; j0 < 511; j0++) {
        val1f[0] = 1;
        for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * j0;
        if (j0 < 300)
          lsq5.makeNorm(val1f, 1.0f, val12f[j0]);
        else
          lsq5a.makeNorm(val1f, 1.0f, val12f[j0]);
      }
      val1f[0] = 1;
      for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * 511;
      lsq5.makeNorm(val1f, 1.0f, val12f[511]);
      cout << "Merge = " << lsq5.merge(lsq5a);
      cout << ", Invert = " << lsq5.invert(nr1);
      cout << ", rank=" << nr1 << endl;
      lsq5.solve(sol1);
      sd1 = lsq5.getSD();
      mu1 = lsq5.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 6 unknowns --- float --- merged --- indexed ---" << endl;
    {
      LSQFit lsq5(6);
      LSQFit lsq5a(6);
      unsigned int ixa[6] = {0, 4, 3, 2, 5, 1};
      unsigned int ixreva[6] = {0, 5, 3, 2, 1, 4};
      unsigned int *ix = ixa;
      unsigned int *ixrev = ixreva;
      for (int j0 = 0; j0 < 511; j0++) {
        if (j0 < 300) {
          val1f[0] = 1;
          for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * j0;
          lsq5.makeNorm(val1f, 1.0f, val12f[j0]);
        } else {
          val1f[ixrev[0]] = 1;
          for (unsigned int j1 = 1; j1 < 6; j1++) val1f[ixrev[j1]] = val1f[ixrev[j1 - 1]] * j0;
          lsq5a.makeNorm(val1f, 1.0f, val12f[j0]);
        }
      }
      val1f[0] = 1;
      for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * 511;
      lsq5.makeNorm(val1f, 1.0f, val12f[511]);
      cout << "Merge = " << lsq5.merge(lsq5a, 6, ix);
      cout << ", Invert = " << lsq5.invert(nr1);
      cout << ", rank=" << nr1 << endl;
      lsq5.solve(sol1);
      sd1 = lsq5.getSD();
      mu1 = lsq5.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 6 unknowns --- float --- merged --- indexed[2] -" << endl;
    {
      LSQFit lsq5(6);
      LSQFit lsq5a(6);
      unsigned int ixa[6] = {0, 4, 3, 2, 5, 1};
      unsigned int ixreva[6] = {0, 5, 3, 2, 1, 4};
      unsigned int *ixrev = ixreva;
      std::vector<unsigned int> ixv;
      std::vector<unsigned int> ixrevv;
      for (unsigned int i = 0; i < 6; ++i) {
        ixv.push_back(ixa[i]);
        ixrevv.push_back(ixreva[i]);
      }
      for (int j0 = 0; j0 < 511; j0++) {
        if (j0 < 300) {
          val1f[0] = 1;
          for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * j0;
          lsq5.makeNorm(val1f, 1.0f, val12f[j0]);
        } else {
          val1f[ixrev[0]] = 1;
          for (unsigned int j1 = 1; j1 < 6; j1++) val1f[ixrev[j1]] = val1f[ixrev[j1 - 1]] * j0;
          lsq5a.makeNorm(val1f, 1.0f, val12f[j0]);
        }
      }
      val1f[0] = 1;
      for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * 511;
      lsq5.makeNorm(val1f, 1.0f, val12f[511]);
      cout << "Merge = " << lsq5.merge(lsq5a, 6, ixv);
      cout << ", Invert = " << lsq5.invert(nr1);
      cout << ", rank=" << nr1 << endl;
      lsq5.solve(sol1);
      sd1 = lsq5.getSD();
      mu1 = lsq5.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 6 unknowns --- float ------- indexed ---" << endl;
    {
      LSQFit lsq5(6);
      unsigned int ixa[6] = {0, 4, 3, 2, 5, 1};
      unsigned int ixreva[6] = {0, 5, 3, 2, 1, 4};
      unsigned int *ix = ixa;
      unsigned int *ixrev = ixreva;
      for (int j0 = 0; j0 < 511; j0++) {
        val1f[ixrev[0]] = 1;
        for (unsigned int j1 = 1; j1 < 6; j1++) val1f[ixrev[j1]] = val1f[ixrev[j1 - 1]] * j0;
        lsq5.makeNorm(6, ix, val1f, 1.0f, val12f[j0]);
      }
      val1f[0] = 1;
      for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * 511;
      lsq5.makeNorm(val1f, 1.0f, val12f[511]);
      cout << "Invert = " << lsq5.invert(nr1);
      cout << ", rank=" << nr1 << endl;
      lsq5.solve(sol1);
      sd1 = lsq5.getSD();
      mu1 = lsq5.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 6 unknowns --- float ------- paired ---" << endl;
    {
      LSQFit lsq5(6);
      unsigned int ixreva[6] = {0, 5, 3, 2, 1, 4};
      unsigned int *ixrev = ixreva;
      std::vector<std::pair<unsigned int, float>> valpf(6);
      for (int j0 = 0; j0 < 511; ++j0) {
        val1f[ixrev[0]] = 1;
        for (unsigned int j1 = 1; j1 < 6; ++j1) val1f[ixrev[j1]] = val1f[ixrev[j1 - 1]] * j0;
        for (unsigned int j1 = 0; j1 < 6; ++j1) valpf[j1] = std::make_pair(j1, val1f[ixrev[j1]]);
        lsq5.makeNorm(valpf, 1.0f, val12f[j0]);
      }
      val1f[0] = 1;
      for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * 511;
      lsq5.makeNorm(val1f, 1.0f, val12f[511]);
      cout << "Invert = " << lsq5.invert(nr1);
      cout << ", rank=" << nr1 << endl;
      lsq5.solve(sol1);
      sd1 = lsq5.getSD();
      mu1 = lsq5.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 6 unknowns --- float ---- sorted index ---" << endl;
    {
      LSQFit lsq5(6);
      unsigned int ixa[6] = {0, 4, 3, 2, 5, 1};
      unsigned int ixreva[6] = {0, 5, 3, 2, 1, 4};
      unsigned int *ixrev = ixreva;
      unsigned int *ix = ixa;
      float valpf[6];
      float *valsf = valpf;
      for (int j0 = 0; j0 < 511; ++j0) {
        val1f[ixrev[0]] = 1;
        for (unsigned int j1 = 1; j1 < 6; ++j1) val1f[ixrev[j1]] = val1f[ixrev[j1 - 1]] * j0;
        for (unsigned int j1 = 0; j1 < 6; ++j1) {
          ix[j1] = j1;
          valpf[j1] = val1f[ixrev[j1]];
        }
        lsq5.makeNormSorted(6, ix, valsf, valsf, 1.0f, val12f[j0], val12f[j0]);
      }
      val1f[0] = 1;
      for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * 511;
      lsq5.makeNorm(val1f, 1.0f, val12f[511]);
      val1f[0] = 1;
      for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * 511;
      lsq5.makeNorm(val1f, 1.0f, val12f[511]);
      cout << "Invert = " << lsq5.invert(nr1);
      cout << ", rank=" << nr1 << endl;
      lsq5.solve(sol1);
      sd1 = lsq5.getSD();
      mu1 = lsq5.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 6 unknowns --- float ---- unsorted index-2- ---" << endl;
    {
      LSQFit lsq5(6);
      unsigned int ixa[6] = {0, 4, 3, 2, 5, 1};
      unsigned int ixreva[6] = {0, 5, 3, 2, 1, 4};
      unsigned int *ixrev = ixreva;
      unsigned int *ix = ixa;
      for (int j0 = 0; j0 < 511; ++j0) {
        val1f[ixrev[0]] = 1;
        for (unsigned int j1 = 1; j1 < 6; ++j1) val1f[ixrev[j1]] = val1f[ixrev[j1 - 1]] * j0;
        lsq5.makeNorm(6, ix, val1f, val1f, 1.0f, val12f[j0], val12f[j0]);
      }
      val1f[0] = 1;
      for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * 511;
      lsq5.makeNorm(val1f, 1.0f, val12f[511]);
      val1f[0] = 1;
      for (unsigned int j1 = 1; j1 < 6; j1++) val1f[j1] = val1f[j1 - 1] * 511;
      lsq5.makeNorm(val1f, 1.0f, val12f[511]);
      cout << "Invert = " << lsq5.invert(nr1);
      cout << ", rank=" << nr1 << endl;
      lsq5.solve(sol1);
      sd1 = lsq5.getSD();
      mu1 = lsq5.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 6 unknowns --- set --------" << endl;
    {
      LSQFit lsq5;
      lsq5.set(6, LSQReal());
      lsq5.set(1e-8);
      for (int j0 = 0; j0 < 512; j0++) {
        val1[0] = 1;
        for (unsigned int j1 = 1; j1 < 6; j1++) val1[j1] = val1[j1 - 1] * j0;
        lsq5.makeNorm(val1, 1.0, val12[j0]);
      }
      cout << "Invert = " << lsq5.invert(nr1);
      cout << ", rank=" << nr1 << endl;
      lsq5.solve(sol1);
      sd1 = lsq5.getSD();
      mu1 = lsq5.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 6 unknowns ---  =  --------" << endl;
    {
      LSQFit lsq6;
      lsq6 = lsq5;
      lsq6.solve(sol1);
      sd1 = lsq5.getSD();
      mu1 = lsq5.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 0.0006) << ", "
             << Y(mu1, 0.0006) << endl;
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 6 unknowns --- copy -------" << endl;
    {
      LSQFit lsq6(lsq5);
      lsq6.solve(sol1);
      sd1 = lsq6.getSD();
      mu1 = lsq6.getWeightedSD();
      for (unsigned int i = 0; i < 6; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 0.0006) << ", "
             << Y(mu1, 0.0006) << endl;
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 3 angles -------" << endl;
    {
      LSQFit lsq5(3);
      float *val = new float[3];
      val[0] = 1;
      val[1] = 0;
      val[2] = 0;
      lsq5.makeNorm(val, 1.0f, -90.0f);
      val[0] = 1;
      val[1] = 1;
      val[2] = 0;
      lsq5.makeNorm(val, 1.0f, -45.0f);
      val[0] = 1;
      val[1] = 1;
      val[2] = 1;
      lsq5.makeNorm(val, 1.0f, 1.0f);
      lsq5.invert(nr1);
      lsq5.solve(sol1);
      sd1 = lsq5.getSD();
      mu1 = lsq5.getWeightedSD();
      for (unsigned int i = 0; i < 3; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
      delete[] val;
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 3 angles - constraint 180" << endl;
    {
      LSQFit lsq5(3, 1);
      float *val = new float[3];
      val[0] = 1;
      val[1] = 0;
      val[2] = 0;
      lsq5.makeNorm(val, 1.0f, 90.0f);
      val[0] = 0;
      val[1] = 1;
      val[2] = 0;
      lsq5.makeNorm(val, 1.0f, 45.0f);
      val[0] = 0;
      val[1] = 0;
      val[2] = 1;
      lsq5.makeNorm(val, 1.0f, 46.0f);
      val[0] = 1;
      val[1] = 1;
      val[2] = 1;
      lsq5.setConstraint(0, val, 180.0f);
      lsq5.invert(nr1);
      lsq5.solve(sol1);
      sd1 = lsq5.getSD();
      mu1 = lsq5.getWeightedSD();
      for (unsigned int i = 0; i < 3; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
      delete[] val;
    }

    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 3 angles - add constraint 180" << endl;
    {
      LSQFit lsq5(3);
      float *val = new float[3];
      val[0] = 1;
      val[1] = 0;
      val[2] = 0;
      lsq5.makeNorm(val, 1.0f, 90.0f);
      val[0] = 0;
      val[1] = 1;
      val[2] = 0;
      lsq5.makeNorm(val, 1.0f, 45.0f);
      val[0] = 0;
      val[1] = 0;
      val[2] = 1;
      lsq5.makeNorm(val, 1.0f, 46.0f);
      val[0] = 1;
      val[1] = 1;
      val[2] = 1;
      lsq5.addConstraint(val, 180.0f);
      lsq5.invert(nr1);
      lsq5.solve(sol1);
      sd1 = lsq5.getSD();
      mu1 = lsq5.getWeightedSD();
      for (unsigned int i = 0; i < 3; i++) {
        cout << "Sol" << i << ": " << Y(sol1[i], 1e-12) << ", " << Y(sd1, 1e-5) << ", "
             << Y(mu1, 1e-5) << endl;
      }
      delete[] val;
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Complex-----------------------" << endl;
    LSQFit lsqc1(N, LSQComplex());
    for (unsigned int i = 0; i < M; i++) {
      cout << "(" << i << "): " << ", wt: " << wt[i] << ", ob: " << cob[i] << endl;
      cceit = cce[i];
      lsqc1.makeNorm(cceit, wt[i], cob[i], LSQFit::COMPLEX);
    }
    showdt(lsqc1);
    unsigned int nr;
    lsqc1.invert(nr);
    showdt(lsqc1);
    lsqc1.solve(sol);
    mu = lsq5.getSD();
    me = lsq5.getWeightedSD();
    cout << "Sol";
    for (unsigned int i4 = 0; i4 < 2 * N; i4++) {
      cout << ": " << sol[i4];
    }
    cout << endl << "mu: " << Y(mu, 1e-5) << ", me: " << Y(me, 1e-5) << endl;
    {
      double cv[2 * N][2 * N];
      lsqc1.getCovariance(&cv[0][0]);
      for (unsigned int i5 = 0; i5 < 2 * N; i5++) {
        cout << "Cov(" << i5 << ")";
        for (unsigned int i6 = 0; i6 < 2 * N; i6++) {
          cout << ": " << Y(cv[i5][i6]);
        }
        cout << endl;
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Complex------  other calls ----------" << endl;
    {
      LSQFit lsqc1(N, LSQComplex());
      for (unsigned int i = 0; i < M; i++) {
        cceit = cce[i];
        dcceit = dcce[i];
        lsqc1.makeNorm(cceit, wt[i] / 2, cob[i], LSQFit::COMPLEX);
        lsqc1.makeNorm(dcceit, wt[i] / 2.0, dcob[i], LSQFit::COMPLEX);
      }
      unsigned int nr;
      lsqc1.invert(nr);
      lsqc1.solve(sol);
      mu = lsq5.getSD();
      me = lsq5.getWeightedSD();
      cout << "Sol";
      for (unsigned int i4 = 0; i4 < 2 * N; i4++) {
        cout << ": " << sol[i4];
      }
      cout << endl << "mu: " << Y(mu, 1e-5) << ", me: " << Y(me, 1e-5) << endl;
      lsqc1.solve(csol);
      muf = lsqc1.getSD();
      sdf = lsqc1.getWeightedSD();
      cout << "Sol";
      for (unsigned int i4 = 0; i4 < N; i4++) {
        cout << ": " << csol[i4];
      }
      cout << endl << "mu: " << Y(muf, 1e-5) << ", me: " << Y(sdf, 1e-5) << endl;
      DComplex dcsol[N1];
      lsqc1.solve(dcsol);
      mu = lsqc1.getSD();
      me = lsqc1.getWeightedSD();
      cout << "Sol";
      for (unsigned int i4 = 0; i4 < N; i4++) {
        cout << ": " << dcsol[i4];
      }
      cout << endl << "mu: " << Y(mu, 1e-5) << ", me: " << Y(me, 1e-5) << endl;
      {
        double cv[2 * N][2 * N];
        Complex ccv[N][N];
        DComplex dccv[N][N];
        lsqc1.getCovariance(&cv[0][0]);
        for (unsigned int i5 = 0; i5 < 2 * N; i5++) {
          cout << "Cov(" << i5 << ")";
          for (unsigned int i6 = 0; i6 < 2 * N; i6++) {
            cout << ": " << Y(cv[i5][i6]);
          }
          cout << endl;
        }
        lsqc1.getCovariance(&ccv[0][0]);
        for (unsigned int i5 = 0; i5 < N; i5++) {
          cout << "Cov(" << i5 << ")";
          for (unsigned int i6 = 0; i6 < N; i6++) {
            cout << ": " << Y(ccv[i5][i6]);
          }
          cout << endl;
        }
        lsqc1.getCovariance(&dccv[0][0]);
        for (unsigned int i5 = 0; i5 < N; i5++) {
          cout << "Cov(" << i5 << ")";
          for (unsigned int i6 = 0; i6 < N; i6++) {
            cout << ": " << Y(dccv[i5][i6]);
          }
          cout << endl;
        }
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Complex-Rank------------------" << endl;
    {
      for (unsigned int i = N - 1; i < M; i += N) {
        cob[i] = cob[i - 1];
        for (unsigned int i1 = 0; i1 < N; i1++) {
          cce[i][i1] = cce[i - 1][i1];
        }
      }
    }
    unsigned int i2;
    {
      LSQFit lsqc1(N, LSQComplex());
      for (unsigned int i = 0; i < M; i++) {
        cout << "(" << i << "): " << ", wt: " << wt[i] << ", ob: " << cob[i] << endl;
        cceit = cce[i];
        lsqc1.makeNorm(cceit, wt[i], cob[i], LSQFit::COMPLEX);
      }
      showdt(lsqc1);
      unsigned int nr;
      lsqc1.invert(nr, true);
      showdt(lsqc1);
      lsqc1.solve(sol);
      mu = lsqc1.getSD();
      me = lsqc1.getWeightedSD();
      cout << "Sol";
      for (unsigned int i4 = 0; i4 < 2 * N; i4++) {
        cout << ": " << sol[i4];
      }
      cout << endl << "mu: " << Y(mu, 1e-5) << ", me: " << Y(me, 1e-5) << endl;
      {
        for (unsigned int i = 0; i < M; i++) {
          DComplex cd1(0, 0);
          for (unsigned int i1 = 0; i1 < N; i1++) {
            cd1 += DComplex(sol[2 * i1], sol[2 * i1 + 1]) * DComplex(cce[i][i1]);
          }
          cout << "LIN= " << cob[i] << "	LCHECK= " << cd1 << endl;
        }
      }
      i2 = lsqc1.getDeficiency();
      for (unsigned int i = 0; i < i2; ++i) {
        ceqit = ceq[i];
        lsqc1.getConstraint(i, ceqit);
      }
      for (unsigned int i = 0; i < i2 / 2; ++i) {
        cceqit = cceq[i];
        lsqc1.getConstraint(i, cceqit);
      }
      for (unsigned int i = 0; i < i2 / 2; ++i) {
        dcceqit = dcceq[i];
        lsqc1.getConstraint(i, dcceqit);
      }
      for (unsigned int i3 = 0; (int)i3 < (int)i2; i3++) {
        cout << "Constraint(" << i3 << ")";
        for (unsigned int i4 = 0; i4 < 2 * N; i4++) {
          cout << ": " << ceq[i3][i4];
        }
        cout << endl;
      }
      for (unsigned int i3 = 0; (int)i3 < (int)i2 / 2; i3++) {
        cout << "Constraint(" << i3 << ")";
        for (unsigned int i4 = 0; i4 < N; i4++) {
          cout << ": " << cceq[i3][i4];
        }
        cout << endl;
      }
      {
        DComplex cd1(0, 0);
        for (unsigned int i3 = 0; i3 < i2; i3++) {
          for (unsigned int i = 0; i < N; i++) {
            cd1 += sol[2 * i] * ceq[i3][2 * i] + sol[2 * i + 1] * ceq[i3][2 * i + 1];
          }
          cout << "Gives: " << Y(cd1) << endl;
        }
      }
      {
        double cv[2 * N][2 * N];
        lsqc1.getCovariance(&cv[0][0]);
        for (unsigned int i5 = 0; i5 < 2 * N; i5++) {
          cout << "Cov(" << i5 << ")";
          for (unsigned int i6 = 0; i6 < 2 * N; i6++) {
            cout << ": " << Y(cv[i5][i6]);
          }
          cout << endl;
        }
      }
      cout << "---------------------------------------------------" << endl;
    }

    cout << "Complex+Constraint------------" << endl;
    {
      LSQFit lsqc1(N, LSQComplex(), i2 / 2);
      for (unsigned int i = 0; i < M; i++) {
        cout << "(" << i << "): " << ", wt: " << wt[i] << ", ob: " << cob[i] << endl;
        cceit = cce[i];
        lsqc1.makeNorm(cceit, wt[i], cob[i], LSQFit::COMPLEX);
      }
      showdt(lsqc1);
      for (unsigned int i = 0; i < i2; ++i)
        for (unsigned int j = 0; j < N; ++j) {
          cout << ": " << ceq[i][j] << endl;
        }
      for (unsigned int i = 0; i < i2; ++i) {
        ceqit = ceq[i];
        lsqc1.setConstraint(i, ceqit, 0.0);
      }
      showdt(lsqc1);
      unsigned int nr;
      lsqc1.invert(nr, true);
      showdt(lsqc1);
      lsqc1.solve(sol);
      mu = lsqc1.getSD();
      me = lsqc1.getWeightedSD();
      cout << "Sol";
      for (unsigned int i4 = 0; i4 < 2 * N; i4++) {
        cout << ": " << sol[i4];
      }
      cout << endl << "mu: " << Y(mu, 1e-5) << ", me: " << Y(me, 1e-5) << endl;
      {
        double cv[2 * N][2 * N];
        lsqc1.getCovariance(&cv[0][0]);
        for (unsigned int i5 = 0; i5 < 2 * N; i5++) {
          cout << "Cov(" << i5 << ")";
          for (unsigned int i6 = 0; i6 < 2 * N; i6++) {
            cout << ": " << Y(cv[i5][i6]);
          }
          cout << endl;
        }
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Complex+Complex Constraint------------" << endl;
    {
      LSQFit lsqc1(N, LSQComplex(), i2 / 2);
      for (unsigned int i = 0; i < M; i++) {
        cceit = cce[i];
        lsqc1.makeNorm(cceit, wt[i], cob[i], LSQFit::COMPLEX);
      }
      for (unsigned int i = 0; i < i2 / 2; ++i) {
        cceqit = cceq[i];
        lsqc1.setConstraint(i, cceqit, Complex(0, 0));
      }
      showdt(lsqc1);
      unsigned int nr;
      lsqc1.invert(nr, true);
      showdt(lsqc1);
      lsqc1.solve(sol);
      mu = lsqc1.getSD();
      me = lsqc1.getWeightedSD();
      cout << "Sol";
      for (unsigned int i4 = 0; i4 < 2 * N; i4++) {
        cout << ": " << sol[i4];
      }
      cout << endl << "mu: " << Y(mu, 1e-5) << ", me: " << Y(me, 1e-5) << endl;
      {
        double cv[2 * N][2 * N];
        lsqc1.getCovariance(&cv[0][0]);
        for (unsigned int i5 = 0; i5 < 2 * N; i5++) {
          cout << "Cov(" << i5 << ")";
          for (unsigned int i6 = 0; i6 < 2 * N; i6++) {
            cout << ": " << Y(cv[i5][i6]);
          }
          cout << endl;
        }
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Complex+DComplex Constraint------------" << endl;
    {
      LSQFit lsqc1(N, LSQComplex(), i2 / 2);
      for (unsigned int i = 0; i < M; i++) {
        cceit = cce[i];
        lsqc1.makeNorm(cceit, wt[i], cob[i], LSQFit::COMPLEX);
      }
      for (unsigned int i = 0; i < i2 / 2; ++i) {
        dcceqit = dcceq[i];
        lsqc1.setConstraint(i, dcceqit, DComplex(0, 0));
      }
      showdt(lsqc1);
      unsigned int nr;
      lsqc1.invert(nr, true);
      showdt(lsqc1);
      lsqc1.solve(sol);
      mu = lsqc1.getSD();
      me = lsqc1.getWeightedSD();
      cout << "Sol";
      for (unsigned int i4 = 0; i4 < 2 * N; i4++) {
        cout << ": " << sol[i4];
      }
      cout << endl << "mu: " << Y(mu, 1e-5) << ", me: " << Y(me, 1e-5) << endl;
      {
        double cv[2 * N][2 * N];
        lsqc1.getCovariance(&cv[0][0]);
        for (unsigned int i5 = 0; i5 < 2 * N; i5++) {
          cout << "Cov(" << i5 << ")";
          for (unsigned int i6 = 0; i6 < 2 * N; i6++) {
            cout << ": " << Y(cv[i5][i6]);
          }
          cout << endl;
        }
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "DComplex Non-linear------------" << endl;
    {
      LSQFit lnl(3, LSQComplex());
      const unsigned int n = 100;
      double x[n];
      double y[n];
      for (unsigned int i = 0; i < n; i++) {
        x[i] = i * 0.5;
        y[i] = 20 * exp(-(((x[i] - 25) / 4) * ((x[i] - 25) / 4)));
      }
      DComplex sol[3] = {DComplex(10), DComplex(20), DComplex(2)};
      DComplex una[3];
      DComplex *un = una;
      DComplex kn[1];
      const int Niter = 30;
      lnl.setMaxIter(Niter);
      unsigned int nr;
      Timer tim1;
      tim1.mark();
      while (!lnl.isReady()) {
        for (unsigned int i = 0; i < n; i++) {
          DComplex A = sol[0] * exp(-(((x[i] - sol[1]) / sol[2]) * ((x[i] - sol[1]) / sol[2])));
          DComplex b = 2.0 * (x[i] - sol[1]) / sol[2];
          un[0] = A / sol[0];
          un[1] = b * A / sol[2];
          un[2] = b * b * A / 2.0 / sol[2];
          kn[0] = y[i] - A;
          lnl.makeNorm(un, 1.0, kn[0], LSQFit::COMPLEX);
        }
        if (!lnl.solveLoop(nr, sol)) {
          cout << "Error in loop: " << nr << endl;
          break;
        }
      }
      mu = lnl.getSD();
      me = lnl.getWeightedSD();
      cout << "Iterations: " << lnl.nIterations() << endl;
      cout << "Ready:      " << lnl.readyText() << endl;
      cout << "Sol:        " << sol[0] << ", " << sol[1] << ", " << sol[2] << endl;
      cout << "me:         " << mu << ", " << me << endl;
      cerr << "User time:  " << tim1.user() << endl;
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Complex Non-linear------------" << endl;
    {
      LSQFit lnl(3, LSQComplex());
      const unsigned int n = 100;
      float x[n];
      float y[n];
      for (unsigned int i = 0; i < n; i++) {
        x[i] = i * 0.5;
        y[i] = 20 * exp(-(((x[i] - 25) / 4) * ((x[i] - 25) / 4)));
      }
      Complex sol[3] = {Complex(10), Complex(20), Complex(2)};
      Complex una[3];
      Complex *un = una;
      Complex kn[1];
      float mu, me;
      const int Niter = 30;
      lnl.setMaxIter(Niter);
      unsigned int nr;
      Timer tim1;
      tim1.mark();
      while (!lnl.isReady()) {
        for (unsigned int i = 0; i < n; i++) {
          Complex A = sol[0] * exp(-(((x[i] - sol[1]) / sol[2]) * ((x[i] - sol[1]) / sol[2])));
          Complex b = 2.0f * (x[i] - sol[1]) / sol[2];
          un[0] = A / sol[0];
          un[1] = b * A / sol[2];
          un[2] = b * b * A / 2.0f / sol[2];
          kn[0] = y[i] - A;
          lnl.makeNorm(un, 1.0f, kn[0], LSQFit::COMPLEX);
        }
        if (!lnl.solveLoop(nr, sol)) {
          cout << "Error in loop: " << nr << endl;
          break;
        }
      }
      mu = lnl.getSD();
      me = lnl.getWeightedSD();
      cout << "Iterations: " << lnl.nIterations() << endl;
      cout << "Ready:      " << lnl.readyText() << endl;
      cout << "Sol:       " << sol[0] << ", " << sol[1] << ", " << sol[2] << endl;
      if (mu == me && mu < 1e-7) {
        cout << "me:        " << 0.0 << ", " << 0.0 << endl;
      } else {
        cout << "me:        " << mu << ", " << me << endl;
      }
      cerr << "User time: " << tim1.user() << endl;
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Complex -- all types ----------" << endl;
    cout << "Complex -- COMPLEX ------------" << endl;
    {
      // Condition equations for x+y=2,3i; x-y=4,1i;
      DComplex ce[2][3] = {{DComplex(1, 0), DComplex(1, 0), DComplex(0, 0)},
                           {DComplex(1, 0), DComplex(-1, 0), DComplex(0, 0)}};
      DComplex cer[2][3] = {{DComplex(1, 0), DComplex(1, 0), DComplex(0, 0)},
                            {DComplex(-1, 0), DComplex(1, 0), DComplex(0, 0)}};
      DComplex *ceit;
      DComplex *cerit;
      unsigned int cindexa[2] = {1, 0};
      unsigned int *cindex = cindexa;
      DComplex m[2] = {DComplex(2, 3), DComplex(4, 1)};
      // Solution and error area
      DComplex sol[3];
      double sd, mu;
      unsigned int rank;
      bool ok;
      // LSQFit area
      LSQFit fit(2, LSQComplex());
      // Make normal equation
      for (unsigned int i = 0; i < 2; i++) {
        ceit = ce[i];
        fit.makeNorm(ceit, 1.0, m[i], LSQFit::COMPLEX);
      }
      // Invert and show
      ok = fit.invert(rank);
      cout << "ok? " << ok << "; rank: " << rank << endl;
      // Solve and show
      if (ok) {
        fit.solve(sol);
        sd = fit.getSD();
        mu = fit.getWeightedSD();
        for (unsigned int i = 0; i < 2; i++) cout << "Sol" << i << ": " << sol[i] << endl;
        cout << "sd: " << sd << "; mu: " << mu << endl;
      }
      cout << "Complex -- COMPLEX ------------ indexed ---" << endl;
      fit.set(2, LSQComplex());
      // Make normal equation
      for (unsigned int i = 0; i < 2; i++) {
        cerit = cer[i];
        fit.makeNorm(2, cindex, cerit, 1.0, m[i], LSQFit::COMPLEX);
      }
      // Invert and show
      ok = fit.invert(rank);
      cout << "ok? " << ok << "; rank: " << rank << endl;
      // Solve and show
      if (ok) {
        fit.solve(sol);
        sd = fit.getSD();
        mu = fit.getWeightedSD();
        for (unsigned int i = 0; i < 2; i++) cout << "Sol" << i << ": " << sol[i] << endl;
        cout << "sd: " << sd << "; mu: " << mu << endl;
      }
      cout << "Complex -- ASREAL -------------" << endl;
      // Retry with ASREAL type
      fit.set(2, LSQComplex());
      for (unsigned int i = 0; i < 2; i++) {
        ceit = ce[i];
        fit.makeNorm(ceit, 1.0, m[i], LSQFit::ASREAL);
      }
      ok = fit.invert(rank);
      cout << "ok? " << ok << "; rank: " << rank << endl;
      if (ok) {
        fit.solve(sol);
        sd = fit.getSD();
        mu = fit.getWeightedSD();
        for (unsigned int i = 0; i < 2; i++) cout << "Sol" << i << ": " << sol[i] << endl;
        cout << "sd: " << sd << "; mu: " << mu << endl;
      }
      cout << "Complex -- ASREAL ------------- indexed ---" << endl;
      fit.set(2, LSQComplex());
      for (unsigned int i = 0; i < 2; i++) {
        cerit = cer[i];
        fit.makeNorm(2, cindex, cerit, 1.0, m[i], LSQFit::ASREAL);
      }
      ok = fit.invert(rank);
      cout << "ok? " << ok << "; rank: " << rank << endl;
      if (ok) {
        fit.solve(sol);
        sd = fit.getSD();
        mu = fit.getWeightedSD();
        for (unsigned int i = 0; i < 2; i++) cout << "Sol" << i << ": " << sol[i] << endl;
        cout << "sd: " << sd << "; mu: " << mu << endl;
      }
      cout << "Complex -- SEPARABLE ----------" << endl;
      // Retry with SEPARABLE type: note # of unknowns!
      fit.set(1, LSQComplex());
      m[0] = DComplex(2, 3);
      m[1] = DComplex(2, -3);
      for (unsigned int i = 0; i < 2; i++) {
        ceit = ce[i];
        fit.makeNorm(ceit, 1.0, m[i], LSQFit::SEPARABLE);
      }
      ok = fit.invert(rank);
      cout << "ok? " << ok << "; rank: " << rank << endl;
      if (ok) {
        fit.solve(sol);
        sd = fit.getSD();
        mu = fit.getWeightedSD();
        for (unsigned int i = 0; i < 1; i++) cout << "Sol" << i << ": " << sol[i] << endl;
        if (sd == mu && mu < 1e-7) {
          cout << "sd: " << 0.0 << "; mu: " << 0.0 << endl;
        } else {
          cout << "sd: " << sd << "; mu: " << mu << endl;
        }
      }
      cout << "Complex -- SEPARABLE ---------- indexed ---" << endl;
      // Retry with SEPARABLE type: note # of unknowns!
      fit.set(1, LSQComplex());
      for (unsigned int i = 0; i < 2; i++) {
        cerit = cer[i];
        fit.makeNorm(2, cindex, cerit, 1.0, m[i], LSQFit::SEPARABLE);
      }
      ok = fit.invert(rank);
      cout << "ok? " << ok << "; rank: " << rank << endl;
      if (ok) {
        fit.solve(sol);
        sd = fit.getSD();
        mu = fit.getWeightedSD();
        for (unsigned int i = 0; i < 1; i++) cout << "Sol" << i << ": " << sol[i] << endl;
        if (sd == mu && mu < 1e-7) {
          cout << "sd: " << 0.0 << "; mu: " << 0.0 << endl;
        } else {
          cout << "sd: " << sd << "; mu: " << mu << endl;
        }
      }
      cout << "Complex -- CONJUGATE ----------" << endl;
      // Retry with CONJUGATE type: note # of unknowns!
      fit.set(1, LSQComplex());
      m[0] = DComplex(2, 0);
      m[1] = DComplex(0, 1);
      for (unsigned int i = 0; i < 2; i++) {
        ceit = ce[i];
        fit.makeNorm(ceit, 1.0, m[i], LSQFit::CONJUGATE);
      }
      ok = fit.invert(rank, true);
      cout << "ok? " << ok << "; rank: " << rank << endl;
      if (ok) {
        fit.solve(sol);
        sd = fit.getSD();
        mu = fit.getWeightedSD();
        for (unsigned int i = 0; i < 1; i++) cout << "Sol" << i << ": " << sol[i] << endl;
        cout << "sd: " << sd << "; mu: " << mu << endl;
      }
      cout << "Complex -- CONJUGATE ---------- indexed ---" << endl;
      // Retry with CONJUGATE type: note # of unknowns!
      fit.set(1, LSQComplex());
      m[0] = DComplex(2, 0);
      m[1] = DComplex(0, 1);
      for (unsigned int i = 0; i < 2; i++) {
        cerit = cer[i];
        fit.makeNorm(2, cindex, cerit, 1.0, m[i], LSQFit::CONJUGATE);
      }
      ok = fit.invert(rank, true);
      cout << "ok? " << ok << "; rank: " << rank << endl;
      if (ok) {
        fit.solve(sol);
        sd = fit.getSD();
        mu = fit.getWeightedSD();
        for (unsigned int i = 0; i < 1; i++) cout << "Sol" << i << ": " << sol[i] << endl;
        cout << "sd: " << sd << "; mu: " << mu << endl;
      }
    }
    cout << "---------------------------------------------------" << endl;

    cout << "Non-linear------------" << endl;
    {
      LSQFit lnl(3);
      const unsigned int n = 100;
      double x[n];
      double y[n];
      for (unsigned int i = 0; i < n; i++) {
        x[i] = i * 0.5;
        y[i] = 20 * exp(-(((x[i] - 25) / 4) * ((x[i] - 25) / 4)));
      }
      double sol[3] = {10, 20, 2};
      double una[3];
      double *un = una;

      double kn[1];
      const int Niter = 30;
      lnl.setMaxIter(Niter);
      unsigned int nr;
      Timer tim1;
      tim1.mark();
      while (!lnl.isReady()) {
        for (unsigned int i = 0; i < n; i++) {
          double A = sol[0] * exp(-(((x[i] - sol[1]) / sol[2]) * ((x[i] - sol[1]) / sol[2])));
          double b = 2 * (x[i] - sol[1]) / sol[2];
          un[0] = A / sol[0];
          un[1] = b * A / sol[2];
          un[2] = b * b * A / 2 / sol[2];
          kn[0] = y[i] - A;
          lnl.makeNorm(un, 1.0, kn[0]);
        }
        if (!lnl.solveLoop(nr, sol)) {
          cout << "Error in loop: " << nr << endl;
          break;
        }
      }
      mu = lnl.getSD();
      me = lnl.getWeightedSD();
      cout << "Iterations: " << lnl.nIterations() << endl;
      cout << "Ready:      " << lnl.readyText() << endl;
      cout << "Sol:       " << sol[0] << ", " << sol[1] << ", " << sol[2] << endl;
      if (mu == me && mu < 1e-15) {
        mu = 0;
        me = 0;
      }
      cout << "me:        " << mu << ", " << me << endl;
      cerr << "User time: " << tim1.user() << endl;
    }
    {
      cout << "Non-linear with 1.0 (5% of max) noise ------------" << endl;
      LSQFit lnl(3);
      const unsigned int n = 100;
      double x[n];
      double y[n];
      for (unsigned int i = 0; i < n; i++) {
        x[i] = i * 0.5;
        y[i] = 20 * exp(-(((x[i] - 25) / 4) * ((x[i] - 25) / 4)));
      }
      MLCG genit;
      Normal noise(&genit, 0.0, 1.0);
      for (unsigned int i = 0; i < n; i++) {
        y[i] += noise();
      }
      double sol[3] = {10, 20, 2};
      double *un = new double[3];

      double kn[1];
      const int Niter = 30;
      lnl.setMaxIter(2 * Niter);
      unsigned int nr;
      Timer tim1;
      tim1.mark();
      while (!lnl.isReady()) {
        for (unsigned int i = 0; i < n; i++) {
          double A = sol[0] * exp(-(((x[i] - sol[1]) / sol[2]) * ((x[i] - sol[1]) / sol[2])));
          double b = 2 * (x[i] - sol[1]) / sol[2];
          un[0] = A / sol[0];
          un[1] = b * A / sol[2];
          un[2] = b * b * A / 2 / sol[2];
          kn[0] = y[i] - A;
          lnl.makeNorm(un, 1.0, kn[0]);
        }
        if (!lnl.solveLoop(nr, sol)) {
          cout << "Error in loop: " << nr << endl;
          break;
        }
      }
      mu = lnl.getSD();
      me = lnl.getWeightedSD();
      cout << "Iterations: " << lnl.nIterations() << endl;
      cout << "Ready:      " << lnl.readyText() << endl;
      cout << "Sol:       " << sol[0] << ", " << sol[1] << ", " << sol[2] << endl;
      cout << "me:        " << mu << ", " << me << endl;
      cerr << "User time: " << tim1.user() << endl;
      lnl.reset();
      for (unsigned int i = 0; i < n; i++) {
        double A = sol[0] * exp(-(((x[i] - sol[1]) / sol[2]) * ((x[i] - sol[1]) / sol[2])));
        double b = 2 * (x[i] - sol[1]) / sol[2];
        un[0] = A / sol[0];
        un[1] = b * A / sol[2];
        un[2] = b * b * A / 2 / sol[2];
        kn[0] = y[i] - A;
        lnl.makeNorm(un, 1.0, kn[0]);
      }
      lnl.invert(nr);
      double sold[3];
      double covd[9];
      lnl.solve(sold);
      mu = lnl.getSD();
      me = lnl.getWeightedSD();
      lnl.getCovariance(covd);
      cout << "Sol:       " << sold[0] << ", " << sold[1] << ", " << sold[2] << endl;
      cout << "me:        " << mu << ", " << me << endl;
      for (unsigned int i = 0; i < 9; i += 3) {
        cout << "Covar: " << Y(covd[i + 0], 1e-16) << ", " << Y(covd[i + 1], 1e-16) << ", "
             << Y(covd[i + 2], 1e-16) << endl;
      }
      cerr << "User time: " << tim1.user() << endl;
      delete[] un;
    }

    cout << "Non-linear---- Float --------" << endl;
    {
      LSQFit lnl(3);
      const unsigned int n = 100;
      double x[n];
      double y[n];
      for (unsigned int i = 0; i < n; i++) {
        x[i] = i * 0.5;
        y[i] = 20 * exp(-(((x[i] - 25) / 4) * ((x[i] - 25) / 4)));
      }
      float sol[3] = {10, 20, 2};
      float muf, mef;
      mef = lnl.getWeightedSD();
      double una[3];
      double *un = una;
      double kn[1];
      const int Niter = 30;
      lnl.setMaxIter(Niter);
      unsigned int nr;
      Timer tim1;
      tim1.mark();
      while (!lnl.isReady()) {
        for (unsigned int i = 0; i < n; i++) {
          double A = sol[0] * exp(-(((x[i] - sol[1]) / sol[2]) * ((x[i] - sol[1]) / sol[2])));
          double b = 2 * (x[i] - sol[1]) / sol[2];
          un[0] = A / sol[0];
          un[1] = b * A / sol[2];
          un[2] = b * b * A / 2 / sol[2];
          kn[0] = y[i] - A;
          lnl.makeNorm(un, 1.0, kn[0]);
        }
        if (!lnl.solveLoop(nr, sol)) {
          cout << "Error in loop: " << nr << endl;
          break;
        }
      }
      muf = lnl.getSD();
      cout << "Iterations: " << lnl.nIterations() << endl;
      cout << "Ready:      " << lnl.readyText() << endl;
      cout << "Sol:       " << sol[0] << ", " << sol[1] << ", " << sol[2] << endl;
      if (muf == mef && muf < 1e-15) {
        muf = 0;
        mef = 0;
      }
      cout << "me:        " << muf << ", " << mef << endl;
      cerr << "User time: " << tim1.user() << endl;
    }

    cout << "---------------------------------------------------" << endl;

    cout << "Real -- 1 unknown --- values near overflow ---" << endl;
    {
      LSQFit fit(1);
      double ce[1] = {0x1p511};
      fit.makeNorm(&ce[0], 1.0, 0x1p510);
      fit.makeNorm(&ce[0], 1.0, 0x3p510);
      unsigned int rank;
      fit.invert(rank);
      double sol[1];
      fit.solve(sol);
      cout << "Sol: " << sol[0] << "; sd: " << fit.getSD() << endl;
    }
    cout << "---------------------------------------------------" << endl;
    cout << "Real -- 1 unknown, 1 constraint --- subnormal normal equation ---" << endl;
    {
      LSQFit fit(1, 1);
      double ce[1] = {0x1p-537};
      double zero[1] = {0};
      double con[1] = {1};
      fit.makeNorm(&ce[0], 1.0, 1.0);
      fit.makeNorm(&zero[0], 1.0, 0.0);
      fit.setConstraint(0, &con[0], 0x1p538);
      unsigned int rank;
      fit.invert(rank);
      double sol[1];
      fit.solve(sol);
      cout << "Sol: " << sol[0] << "; sd: " << fit.getSD() << endl;
    }
    cout << "---------------------------------------------------" << endl;
    cout << "Real -- 2 unknowns, 2 constraints --- large cancelling solution ---" << endl;
    {
      LSQFit fit(2, 2);
      double ce[2] = {1, 1};
      double con0[2] = {1, 0};
      double con1[2] = {0, 1};
      for (unsigned int i = 0; i < 4; i++) fit.makeNorm(&ce[0], 1.0, i % 2 ? -1.0 : 1.0);
      fit.setConstraint(0, &con0[0], 0x1p30);
      fit.setConstraint(1, &con1[0], -0x1p30);
      unsigned int rank;
      fit.invert(rank);
      double sol[2];
      fit.solve(sol);
      cout << "Sol: " << sol[0] << ", " << sol[1] << "; sd: " << fit.getSD()
           << "; chi2: " << fit.getChi2() << endl;
    }
    cout << "---------------------------------------------------" << endl;
    cout << "Real -- 2 unknowns, 2 constraints --- overflowing cancelling solution ---" << endl;
    {
      LSQFit fit(2, 2);
      double ce[2] = {1, 1};
      double con0[2] = {1, 0};
      double con1[2] = {0, 1};
      for (unsigned int i = 0; i < 4; i++) fit.makeNorm(&ce[0], 1.0, i % 2 ? -1.0 : 1.0);
      fit.setConstraint(0, &con0[0], 0x1p512);
      fit.setConstraint(1, &con1[0], -0x1p512);
      unsigned int rank;
      fit.invert(rank);
      double sol[2];
      fit.solve(sol);
      cout << "Sol: " << sol[0] << ", " << sol[1] << "; sd: " << fit.getSD()
           << "; chi2: " << fit.getChi2() << endl;
    }
    cout << "---------------------------------------------------" << endl;
    cout << "Real -- 3 unknowns, 3 constraints --- cancelling rows ---" << endl;
    {
      LSQFit fit(3, 3);
      double ce[3] = {1, 0, 1};
      double ce1[3] = {0, 1, 0};
      double con0[3] = {1, 0, 0};
      double con1[3] = {0, 1, 0};
      double con2[3] = {0, 0, 1};
      for (unsigned int i = 0; i < 4; i++) fit.makeNorm(&ce[0], 1.0, i % 2 ? -1.0 : 1.0);
      fit.makeNorm(&ce1[0], 1.0, 0.0);
      fit.setConstraint(0, &con0[0], 0x1p30);
      fit.setConstraint(1, &con1[0], 1.0);
      fit.setConstraint(2, &con2[0], -0x1p30);
      unsigned int rank;
      fit.invert(rank);
      double sol[3];
      fit.solve(sol);
      cout << "Sol: " << sol[0] << ", " << sol[1] << ", " << sol[2] << "; sd: " << fit.getSD()
           << "; chi2: " << fit.getChi2() << endl;
    }
    cout << "---------------------------------------------------" << endl;
    cout << "Real -- 1 unknown --- subnormal residual ---" << endl;
    {
      LSQFit fit(1);
      double ce[1] = {1};
      double zero[1] = {0};
      fit.makeNorm(&ce[0], 1.0, 0.0);
      fit.makeNorm(&zero[0], 1.0, 0x1p-537);
      unsigned int rank;
      fit.invert(rank);
      double sol[1];
      fit.solve(sol);
      cout << "Sol: " << sol[0] << "; sd: " << fit.getSD() << endl;
    }
    cout << "---------------------------------------------------" << endl;
    cout << "Real -- 2 unknowns, 2 constraints --- solution near overflow ---" << endl;
    {
      LSQFit fit(2, 2);
      double ce[2] = {1, 1};
      double con0[2] = {1, 1};
      double con1[2] = {1, -1};
      for (unsigned int i = 0; i < 4; i++) fit.makeNorm(&ce[0], 1.0, i % 2 ? -1.0 : 1.0);
      fit.setConstraint(0, &con0[0], 0.0);
      fit.setConstraint(1, &con1[0], 0x1p1023);
      unsigned int rank;
      fit.invert(rank);
      double sol[2];
      fit.solve(sol);
      cout << "Sol: " << sol[0] << ", " << sol[1] << "; sd: " << fit.getSD()
           << "; chi2: " << fit.getChi2() << endl;
    }
    cout << "---------------------------------------------------" << endl;
    cout << "Real -- 3 unknowns --- new equations after getCovariance ---" << endl;
    for (unsigned int ncon = 0; ncon < 2; ncon++) {
      double ce[4][3] = {{1, 0, 0}, {0, 1, 0}, {0, 0, 1}, {1, 1, 1}};
      double obs[4] = {1, 2, 3, 20};
      double con[3] = {1, -1, 0};
      LSQFit fit(3, ncon);
      LSQFit fresh(3, ncon);
      if (ncon) {
        fit.setConstraint(0, &con[0], 0.0);
        fresh.setConstraint(0, &con[0], 0.0);
      }
      for (unsigned int i = 0; i < 3; i++) fit.makeNorm(&ce[i][0], 1.0, obs[i]);
      unsigned int rank;
      fit.invert(rank);
      double cov[9];
      fit.getCovariance(cov);
      fit.makeNorm(&ce[3][0], 1.0, obs[3]);
      fit.invert(rank);
      for (unsigned int i = 0; i < 4; i++) fresh.makeNorm(&ce[i][0], 1.0, obs[i]);
      fresh.invert(rank);
      double sol[3];
      double ref[3];
      fit.solve(sol);
      fresh.solve(ref);
      unsigned int again = 0;
      fit.invert(again);
      cout << ncon << " constraint(s); Sol: " << Y(sol[0], 1e-12) << ", " << Y(sol[1], 1e-12)
           << ", " << Y(sol[2], 1e-12) << "; fresh fit: " << Y(ref[0], 1e-12) << ", "
           << Y(ref[1], 1e-12) << ", " << Y(ref[2], 1e-12) << "; rank again: " << again << endl;
    }
    cout << "---------------------------------------------------" << endl;
    cout << "Real -- 2 unknowns --- second constraint after invert ---" << endl;
    {
      double ce0[2] = {1, 0};
      double ce1[2] = {0, 1};
      double con1[2] = {1, -1};
      double con2[2] = {1, 1};
      LSQFit fit(2, 1);
      LSQFit fresh(2, 2);
      fit.setConstraint(0, &con1[0], 0.0);
      fresh.setConstraint(0, &con1[0], 0.0);
      fresh.setConstraint(1, &con2[0], 4.0);
      fit.makeNorm(&ce0[0], 1.0, 1.0);
      fit.makeNorm(&ce1[0], 1.0, 3.0);
      fresh.makeNorm(&ce0[0], 1.0, 1.0);
      fresh.makeNorm(&ce1[0], 1.0, 3.0);
      unsigned int rank;
      double sol[2];
      double ref[2];
      fit.invert(rank);
      fit.solve(sol);
      fit.addConstraint(&con2[0], 4.0);
      bool inv = fit.invert(rank);
      fit.solve(sol);
      fresh.invert(rank);
      fresh.solve(ref);
      cout << "invert " << inv << "; Sol: " << Y(sol[0], 1e-12) << ", " << Y(sol[1], 1e-12)
           << "; fresh fit: " << Y(ref[0], 1e-12) << ", " << Y(ref[1], 1e-12) << endl;
    }
    cout << "---------------------------------------------------" << endl;
    cout << "Real -- 3 unknowns --- full rank after a rank-deficient SVD invert ---" << endl;
    {
      double ce[3][3] = {{1, 1, 0}, {0, 0, 1}, {1, -1, 0}};
      double obs[3] = {2, 3, 0};
      LSQFit fit(3);
      LSQFit fresh(3);
      fit.makeNorm(&ce[0][0], 1.0, obs[0]);
      fit.makeNorm(&ce[1][0], 1.0, obs[1]);
      unsigned int rank1;
      fit.invert(rank1, true);
      fit.makeNorm(&ce[2][0], 1.0, obs[2]);
      unsigned int rank2;
      fit.invert(rank2, true);
      for (unsigned int i = 0; i < 3; i++) fresh.makeNorm(&ce[i][0], 1.0, obs[i]);
      unsigned int rank3;
      fresh.invert(rank3, true);
      double sol[3];
      double ref[3];
      fit.solve(sol);
      fresh.solve(ref);
      cout << "rank: " << rank1 << " -> " << rank2 << "; Sol: " << Y(sol[0], 1e-12) << ", "
           << Y(sol[1], 1e-12) << ", " << Y(sol[2], 1e-12) << "; fresh fit: rank " << rank3 << ", "
           << Y(ref[0], 1e-12) << ", " << Y(ref[1], 1e-12) << ", " << Y(ref[2], 1e-12) << endl;
    }
    cout << "---------------------------------------------------" << endl;
  } catch (std::exception &x) {
    cout << x.what() << endl;
  }
  return 0;
}
