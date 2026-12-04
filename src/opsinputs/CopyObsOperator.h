/*
 * (C) Crown Copyright 2026 Met Office. All rights reserved.
 *
 */

#ifndef OPSINPUTS_COPYOBSOPERATOR_H_
#define OPSINPUTS_COPYOBSOPERATOR_H_

#include <ostream>

#include "oops/base/Variables.h"
#include "ufo/ObsOperatorBase.h"
#include "ufo/ObsOperatorParametersBase.h"

namespace opsinputs {

class CopyObsOperatorParameters : public ufo::ObsOperatorParametersBase {
  OOPS_CONCRETE_PARAMETERS(CopyObsOperatorParameters, ObsOperatorParametersBase)
};

/// Copy the assimilated variables from the ObsSpace's hofx group into H(x).
class CopyObsOperator : public ufo::ObsOperatorBase {
 public:
  typedef CopyObsOperatorParameters Parameters_;

  CopyObsOperator(const ioda::ObsSpace &, const Parameters_ &);

  void simulateObs(const ufo::GeoVaLs &, ioda::ObsVector &, ufo::ObsDiagnostics &,
                   const QCFlags_t &) const override;

  const oops::Variables & requiredVars() const override { return requiredVars_; }

 private:
  void print(std::ostream &) const override;

  const oops::Variables requiredVars_;
};

}  // namespace opsinputs

#endif  // OPSINPUTS_COPYOBSOPERATOR_H_
