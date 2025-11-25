import pytest
from pytest import param, mark

from . import GroupPriorityBehaviour
from . import MultipleActionVars
from . import MultiplePattern
from . import StackedFormula
from . import OpenlistAsPattern
from . import RifLocal
from . import Meta1

custom_test_data = [
        param(GroupPriorityBehaviour,
              id="GroupPriorityBehaviour"),
        param(MultipleActionVars,
              id="MultipleActionVars"),
        param(MultiplePattern,
              id="MultiplePattern"),
        param(StackedFormula,
              id="StackedFormula"),
        param(OpenlistAsPattern,
              id="OpenlistAsPattern"),
        param(RifLocal,
              id="RifLocal"),
        param(Meta1,
              id="Meta1"),
        ]
