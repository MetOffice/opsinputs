/*
 * (C) Crown Copyright 2026 Met Office. All rights reserved.
 *
 */

#include "opsinputs/instantiateObsOperatorFactory.h"

#include "opsinputs/CopyObsOperator.h"
#include "ufo/ObsOperatorBase.h"

namespace opsinputs {

void instantiateObsOperatorFactory() {
  static ufo::ObsOperatorMaker<CopyObsOperator> makerCopyObsOperator_("CopyObsOperator");
}

}  // namespace opsinputs
