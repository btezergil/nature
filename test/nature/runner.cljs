(ns nature.runner
  (:require [doo.runner :refer-macros [doo-tests]]
            [nature.core-test]
            [nature.selection-test]
            [nature.coevolution-test]
            [nature.panel-test]
            [nature.credit-test]
            [nature.oracle-test]
            [nature.continuation-test]
            [nature.panel-selectors-test]
            [nature.fitness-functions-test]
            [nature.genetic-operators-test]
            [nature.initialization-operators-test]
            [nature.monitors-test]
            [nature.population-operators-test]))


(doo-tests 'nature.core-test
           'nature.selection-test
           'nature.coevolution-test
           'nature.panel-test
           'nature.credit-test
           'nature.oracle-test
           'nature.continuation-test
           'nature.panel-selectors-test
           'nature.fitness-functions-test
           'nature.genetic-operators-test
           'nature.initialization-operators-test
           'nature.monitors-test
           'nature.population-operators-test)
