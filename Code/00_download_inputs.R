# Downloads the ACCESS 2015-2018 appended household file ("CEEW - ACCESS20152018 Appended.dta")
# from the ACCESS 2018 Harvard Dataverse deposit (doi:10.7910/DVN/AHFINM, version 2.1, CC0 1.0)
# to Data/raw/access_2015_2018_appended.dta and checks its md5. A file already present with
# the right md5 is skipped. Run by run_all.R.
#
# This is CEEW's August 2026 release of the file. Against the 2019 release used
# for the paper (and deposited with it, doi:10.7910/DVN/YNDP93), it drops the
# interviewer name and replaces supervisor and hamlet names with ids; every
# column the analysis reads is identical, and so are all results.

dest <- here::here("Data", "raw", "access_2015_2018_appended.dta")
id   <- 14135297
md5  <- "3a5ba9578730d731a2163bd87fa7127e"
options(timeout = max(900, getOption("timeout")))

if (file.exists(dest) && unname(tools::md5sum(dest)) == md5) {
  message("ok (present): ", basename(dest))
} else {
  # Dataverse ingests .dta as .tab; format=original returns the deposited .dta
  url <- sprintf("https://dataverse.harvard.edu/api/access/datafile/%d?format=original", id)
  message("downloading: ", basename(dest))
  utils::download.file(url, dest, mode = "wb", quiet = TRUE)
  got <- unname(tools::md5sum(dest))
  if (got != md5) stop(sprintf("md5 mismatch for %s: got %s, expected %s", basename(dest), got, md5))
  message("ok (downloaded): ", basename(dest))
}
