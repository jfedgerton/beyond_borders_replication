

if (!dir.exists("GED_save")) dir.create("GED_save", recursive = TRUE)
file.copy(list.files("GED", full.names = TRUE), "GED_save", recursive = TRUE)  # copy group folders into GED_save/ (script 17 reads GED_save/<group>/)
unlink("GED", recursive = TRUE)
unlink("GED_violence_1", recursive = TRUE)
unlink("GED_violence_3", recursive = TRUE)
