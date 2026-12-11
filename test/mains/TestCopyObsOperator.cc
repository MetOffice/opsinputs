/*
 * (C) Crown Copyright 2026 Met Office. All rights reserved.
 *
 */

#include <memory>
#include <string>
#include <vector>

#include "eckit/config/LocalConfiguration.h"
#include "eckit/testing/Test.h"
#include "ioda/ObsDataVector.h"
#include "ioda/ObsSpace.h"
#include "ioda/ObsVector.h"
#include "oops/base/ObsVariables.h"
#include "oops/mpi/mpi.h"
#include "oops/runs/Run.h"
#include "oops/runs/Test.h"
#include "oops/util/Expect.h"
#include "oops/util/missingValues.h"
#include "oops/util/TimeWindow.h"
#include "opsinputs/instantiateObsOperatorFactory.h"
#include "ufo/GeoVaLs.h"
#include "ufo/ObsDiagnostics.h"
#include "ufo/ObsOperatorBase.h"
#include "ufo/ObsTraits.h"

namespace opsinputs {
namespace test {

CASE("opsinputs/CopyObsOperator") {
  opsinputs::instantiateObsOperatorFactory();

  const auto &config = ::test::TestEnvironment::config();
  for (const auto &obsConfig : config.getSubConfigurations("observations")) {
    ioda::ObsSpace obsSpace(obsConfig.getSubConfiguration("obs space"), oops::mpi::world(),
                          util::TimeWindow(config.getSubConfiguration("time window")),
                          oops::mpi::myself());
    auto params = ufo::ObsOperatorFactory::createParameters("CopyObsOperator");
    params->validateAndDeserialize(obsConfig.getSubConfiguration("obs operator"));
    std::unique_ptr<ufo::ObsOperatorBase> op(ufo::ObsOperatorFactory::create(obsSpace, *params));
    // The operator reads existing hofx, so it should not require any GeoVaLs.
    EXPECT_EQUAL(op->requiredVars().size(), 0);
    // Every assimilated variable should be included in the simulated output.
    EXPECT_EQUAL(op->simulatedVars(), obsSpace.assimvariables());

    const auto locations = op->locations();
    ufo::GeoVaLs geovals(locations, oops::Variables(), std::vector<size_t>());
    ufo::ObsDiagnostics diagnostics(obsSpace, locations, oops::ObsVariables());
    ioda::ObsDataVector<int> flags(obsSpace, obsSpace.assimvariables());
    ioda::ObsVector hofx(obsSpace);
    // Simulation must fail when the input hofx group is absent.
    EXPECT_THROWS(op->simulateObs(geovals, hofx, diagnostics, flags));

    const auto &variables = obsSpace.assimvariables().variables();
    std::vector<std::vector<double>> expected(variables.size());
    for (size_t jvar = 0; jvar < variables.size(); ++jvar) {
      std::vector<float> values(obsSpace.nlocs());
      // Assign values which include missing for second location and
      // have a different value for each location
      for (size_t jloc = 0; jloc < values.size(); ++jloc) {
        values[jloc] = jloc == 1 ? util::missingValue<float>() : 100 * (jvar + 1) + jloc;
        expected[jvar].push_back(values[jloc] == util::missingValue<float>()
                                    ? util::missingValue<double>()
                                    : static_cast<double>(values[jloc]));
      }
      obsSpace.put_db("hofx", variables[jvar], values);
      // Simulation must fail until HofX is present for every assimilated variable.
      if (jvar + 1 < variables.size())
        EXPECT_THROWS(op->simulateObs(geovals, hofx, diagnostics, flags));
    }

    hofx.ones();
    op->simulateObs(geovals, hofx, diagnostics, flags);
    // The output should copy each input HofX value, preserving missing values.
    for (size_t jloc = 0; jloc < hofx.nlocs(); ++jloc) {
      for (size_t jvar = 0; jvar < hofx.nvars(); ++jvar) {
        EXPECT_EQUAL(hofx[jloc * hofx.nvars() + jvar], expected[jvar][jloc]);
      }
    }
  }
}

class CopyObsOperator : public oops::Test {
 private:
  std::string testid() const override { return "opsinputs::test::CopyObsOperator"; }
  void register_tests() const override {}
  void clear() const override {}
};

}  // namespace test
}  // namespace opsinputs

int main(int argc, char **argv) {
  oops::Run run(argc, argv);
  opsinputs::test::CopyObsOperator tests;
  return run.execute(tests);
}
