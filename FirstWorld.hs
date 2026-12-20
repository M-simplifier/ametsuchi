import Ametsuchi.Observe (matches)
import Ametsuchi.Observe.Street
  (referenceGoal, solveStreet)

main :: IO ()
main = print (length (matches result))
  where
    result =
      solveStreet 104 referenceGoal
