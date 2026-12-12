module Solutions.All where

import Advent (AnySolution (..), SolutionId)
import Solutions.Y2015.Day01 qualified as Y2015_01
import Solutions.Y2015.Day02 qualified as Y2015_02
import Solutions.Y2015.Day03 qualified as Y2015_03
import Solutions.Y2015.Day04 qualified as Y2015_04
import Solutions.Y2015.Day05 qualified as Y2015_05
import Solutions.Y2015.Day06 qualified as Y2015_06
import Solutions.Y2015.Day07 qualified as Y2015_07
import Solutions.Y2015.Day08 qualified as Y2015_08
import Solutions.Y2015.Day09 qualified as Y2015_09
import Solutions.Y2015.Day10 qualified as Y2015_10
import Solutions.Y2015.Day11 qualified as Y2015_11
import Solutions.Y2015.Day12 qualified as Y2015_12
import Solutions.Y2015.Day13 qualified as Y2015_13
import Solutions.Y2015.Day14 qualified as Y2015_14
import Solutions.Y2019.Day01 qualified as Y2019_01
import Solutions.Y2019.Day02 qualified as Y2019_02
import Solutions.Y2024.Day01 qualified as Y2024_01
import Solutions.Y2024.Day02 qualified as Y2024_02
import Solutions.Y2024.Day03 qualified as Y2024_03
import Solutions.Y2024.Day04 qualified as Y2024_04
import Solutions.Y2024.Day05 qualified as Y2024_05
import Solutions.Y2025.Day01 qualified as Y2025_01
import Solutions.Y2025.Day02 qualified as Y2025_02
import Solutions.Y2025.Day03 qualified as Y2025_03
import Solutions.Y2025.Day04 qualified as Y2025_04
import Solutions.Y2025.Day05 qualified as Y2025_05
import Solutions.Y2025.Day06 qualified as Y2025_06
import Solutions.Y2025.Day07 qualified as Y2025_07
import Solutions.Y2025.Day08 qualified as Y2025_08
import Solutions.Y2025.Day09 qualified as Y2025_09
import Solutions.Y2026.Day01 qualified as Y2026_01
import Solutions.Y2026.Day02 qualified as Y2026_02
import Solutions.Y2026.Day03 qualified as Y2026_03
import Solutions.Y2026.Day04 qualified as Y2026_04
import Solutions.Y2026.Day05 qualified as Y2026_05
import Solutions.Y2026.Day06 qualified as Y2026_06
import Solutions.Y2026.Day07 qualified as Y2026_07
import Solutions.Y2026.Day08 qualified as Y2026_08
import Solutions.Y2026.Day09 qualified as Y2026_09

solutions :: HashMap SolutionId AnySolution
solutions =
  [ ((2015, 01, 1), AnySolution Y2015_01.solution1)
  , ((2015, 01, 2), AnySolution Y2015_01.solution2)
  , ((2015, 02, 1), AnySolution Y2015_02.solution1)
  , ((2015, 02, 2), AnySolution Y2015_02.solution2)
  , ((2015, 03, 1), AnySolution Y2015_03.solution1)
  , ((2015, 03, 2), AnySolution Y2015_03.solution2)
  , ((2015, 04, 1), AnySolution Y2015_04.solution1)
  , ((2015, 04, 2), AnySolution Y2015_04.solution2)
  , ((2015, 05, 1), AnySolution Y2015_05.solution1)
  , ((2015, 05, 2), AnySolution Y2015_05.solution2)
  , ((2015, 06, 1), AnySolution Y2015_06.solution1)
  , ((2015, 06, 2), AnySolution Y2015_06.solution2)
  , ((2015, 07, 1), AnySolution Y2015_07.solution1)
  , ((2015, 07, 2), AnySolution Y2015_07.solution2)
  , ((2015, 08, 1), AnySolution Y2015_08.solution1)
  , ((2015, 08, 2), AnySolution Y2015_08.solution2)
  , ((2015, 09, 1), AnySolution Y2015_09.solution1)
  , ((2015, 09, 2), AnySolution Y2015_09.solution2)
  , ((2015, 10, 1), AnySolution Y2015_10.solution1)
  , ((2015, 10, 2), AnySolution Y2015_10.solution2)
  , ((2015, 11, 1), AnySolution Y2015_11.solution1)
  , ((2015, 11, 2), AnySolution Y2015_11.solution2)
  , ((2015, 12, 1), AnySolution Y2015_12.solution1)
  , ((2015, 12, 2), AnySolution Y2015_12.solution2)
  , ((2015, 13, 1), AnySolution Y2015_13.solution1)
  , ((2015, 13, 2), AnySolution Y2015_13.solution2)
  , ((2015, 14, 1), AnySolution Y2015_14.solution1)
  , ((2015, 14, 2), AnySolution Y2015_14.solution2)
  , ((2019, 01, 1), AnySolution Y2019_01.solution1)
  , ((2019, 01, 2), AnySolution Y2019_01.solution2)
  , ((2019, 02, 1), AnySolution Y2019_02.solution1)
  , ((2019, 02, 2), AnySolution Y2019_02.solution2)
  , ((2024, 01, 1), AnySolution Y2024_01.solution1)
  , ((2024, 01, 2), AnySolution Y2024_01.solution2)
  , ((2024, 02, 1), AnySolution Y2024_02.solution1)
  , ((2024, 02, 2), AnySolution Y2024_02.solution2)
  , ((2024, 03, 1), AnySolution Y2024_03.solution1)
  , ((2024, 03, 2), AnySolution Y2024_03.solution2)
  , ((2024, 04, 1), AnySolution Y2024_04.solution1)
  , ((2024, 04, 2), AnySolution Y2024_04.solution2)
  , ((2024, 05, 1), AnySolution Y2024_05.solution1)
  , ((2024, 05, 2), AnySolution Y2024_05.solution2)
  , ((2025, 01, 1), AnySolution Y2025_01.solution1)
  , ((2025, 01, 2), AnySolution Y2025_01.solution2)
  , ((2025, 02, 1), AnySolution Y2025_02.solution1)
  , ((2025, 02, 2), AnySolution Y2025_02.solution2)
  , ((2025, 03, 1), AnySolution Y2025_03.solution1)
  , ((2025, 03, 2), AnySolution Y2025_03.solution2)
  , ((2025, 04, 1), AnySolution Y2025_04.solution1)
  , ((2025, 04, 2), AnySolution Y2025_04.solution2)
  , ((2025, 05, 1), AnySolution Y2025_05.solution1)
  , ((2025, 05, 2), AnySolution Y2025_05.solution2)
  , ((2025, 06, 1), AnySolution Y2025_06.solution1)
  , ((2025, 06, 2), AnySolution Y2025_06.solution2)
  , ((2025, 07, 1), AnySolution Y2025_07.solution1)
  , ((2025, 07, 2), AnySolution Y2025_07.solution2)
  , ((2025, 08, 1), AnySolution Y2025_08.solution1)
  , ((2025, 08, 2), AnySolution Y2025_08.solution2)
  , ((2025, 09, 1), AnySolution Y2025_09.solution1)
  , ((2025, 09, 2), AnySolution Y2025_09.solution2)
  , ((2026, 01, 1), AnySolution Y2026_01.solution1)
  , ((2026, 01, 2), AnySolution Y2026_01.solution2)
  , ((2026, 02, 1), AnySolution Y2026_02.solution1)
  , ((2026, 02, 2), AnySolution Y2026_02.solution2)
  , ((2026, 03, 1), AnySolution Y2026_03.solution1)
  , ((2026, 03, 2), AnySolution Y2026_03.solution2)
  , ((2026, 04, 1), AnySolution Y2026_04.solution1)
  , ((2026, 04, 2), AnySolution Y2026_04.solution2)
  , ((2026, 05, 1), AnySolution Y2026_05.solution1)
  , ((2026, 05, 2), AnySolution Y2026_05.solution2)
  , ((2026, 06, 1), AnySolution Y2026_06.solution1)
  , ((2026, 06, 2), AnySolution Y2026_06.solution2)
  , ((2026, 07, 1), AnySolution Y2026_07.solution1)
  , ((2026, 07, 2), AnySolution Y2026_07.solution2)
  , ((2026, 08, 1), AnySolution Y2026_08.solution1)
  , ((2026, 08, 2), AnySolution Y2026_08.solution2)
  , ((2026, 09, 1), AnySolution Y2026_09.solution1)
  , ((2026, 09, 2), AnySolution Y2026_09.solution2)
  ]
