/*
 * (C) Crown Copyright 2026 Met Office. All rights reserved.
 *
 */

#include "opsinputs/CopyObsOperator.h"

#include "ioda/ObsVector.h"

namespace opsinputs {

CopyObsOperator::CopyObsOperator(const ioda::ObsSpace &obsSpace, const Parameters_ &)
    : ObsOperatorBase(obsSpace) {}

void CopyObsOperator::simulateObs(const ufo::GeoVaLs &, ioda::ObsVector &hofx,
                                 ufo::ObsDiagnostics &, const QCFlags_t &) const {
  hofx.read("hofx");
}

void CopyObsOperator::print(std::ostream &os) const {
  os << "CopyObsOperator: copy assimilated variables from the hofx group";
}

}  // namespace opsinputs
