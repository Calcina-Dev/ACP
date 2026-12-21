pkgs <- installed.packages()[, "Package"]
cat("Installed Excel-related packages:\n")
print(grep("xlsx|excel|sheet|write", pkgs, value = TRUE, ignore.case = TRUE))
