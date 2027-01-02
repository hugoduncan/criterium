# Plan

Write the KDE test, see it fail, and correct `kde`. Write the R script and use it in `tests.yml`. Run the R steps locally with `bb act`, in a temporary clone: with no fault, and without the libraries that the packages need. Run all checks. Make one commit for each fix. CI must then prove the R steps, because `act` does not run the macOS job.
