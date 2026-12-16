# Builds a SYNTHETIC data directory for testing the app (never real lab data).
# Usage: Rscript tools/make_test_data.R <out_dir> [cell_pdx_dir]
#   <out_dir>      new data root (created; existing files are not overwritten)
#   [cell_pdx_dir] optional folder holding INV_Cell_Lines.xlsx / INV_PDX_Models.xlsx to copy in
# Start the app on it with:  GULAB_DATA_ROOT=<out_dir> GULAB_AUTH_USER=admin Rscript run_server.R
suppressMessages({library(openxlsx)})
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[[1]] else "/tmp/gulab_test_data"
src <- if (length(args) > 1) args[[2]] else ""
for (d in c("system", "workflow", "inventory", "reference")) dir.create(file.path(out, d), recursive = TRUE, showWarnings = FALSE)
put <- function(df, rel) {
  p <- file.path(out, rel)
  if (file.exists(p)) return(invisible(FALSE))
  wb <- createWorkbook(); addWorksheet(wb, "Sheet1"); writeData(wb, "Sheet1", df); saveWorkbook(wb, p, overwrite = TRUE)
  invisible(TRUE)
}
chr <- function(...) data.frame(..., check.names = FALSE, stringsAsFactors = FALSE)

perms <- c("View Dashboard", "View Inventory", "Manage Inventory", "Perform Physical Count", "Dispose Items", "View Requisitions",
           "Manage Requisitions", "View Reports", "Settings Access", "Manage Users", "Manage Permissions", "Manage Workspace",
           "Manage Controlled Vocabularies", "View Funding Projects", "Manage Funding Projects")
role <- function(name, yes) { r <- chr(Role = name); for (p in perms) r[[p]] <- if (p %in% yes) "Yes" else "No"; r }
put(rbind(role("Super Admin", perms),
          role("Purchaser", c("View Dashboard", "View Inventory", "Manage Inventory", "View Requisitions", "Manage Requisitions", "View Reports", "View Funding Projects")),
          role("Researcher", c("View Dashboard", "View Inventory", "View Requisitions", "View Funding Projects"))), "system/Role_Permissions.xlsx")
put(chr(`User ID` = c("admin", "buyer", "alice", "bob"), `User Name` = c("Admin User", "Buyer Pat", "Alice Researcher", "Bob Researcher"),
        Role = c("Super Admin", "Purchaser", "Researcher", "Researcher"), Status = "Active"), "system/User_Access.xlsx")

invs <- c(INV_Primers = "PR", INV_Plasmids = "PL", INV_Antibodies = "AB", INV_Cell_Lines = "CL", INV_PDX_Models = "PDX", INV_Reagents = "RG",
          INV_Kits = "KT", INV_Consumables = "CS", INV_Equipment = "EQ", INV_PC = "PC")
counters <- chr(`Data Module` = c("Requisitions", "Usage", "Disposal", names(invs)), Prefix = c("REQ", "USE", "DSP", unname(invs)))
# Last Number must match the IDs already in the files (Cell Lines / PDX counters are set by the app itself on first start).
last <- c(Requisitions = 6, INV_Reagents = 2, INV_Consumables = 1, INV_Antibodies = 1, INV_Kits = 1, INV_Primers = 1, INV_Plasmids = 1, INV_Equipment = 1, INV_PC = 1)
counters[["Last Number"]] <- as.character(ifelse(counters$`Data Module` %in% names(last), last[counters$`Data Module`], 0))
counters[["Next ID Preview"]] <- sprintf("GULAB-%s-%08d", counters$Prefix, as.integer(counters[["Last Number"]]) + 1L)
put(counters, "system/ID_Counters.xlsx")

inv_cols <- function(id, ...) chr(`Item ID` = id, ...)
put(inv_cols(c("GULAB-RG-00000001", "GULAB-RG-00000002"), `Item Name` = c("DMEM medium", "Trypsin-EDTA"), `Stock Quantity` = c("10", "4"), Unit = "EA",
             `Location Code` = "FRZ-1", `Catalog Number` = c("11965", "25200"), Notes = ""), "inventory/INV_Reagents.xlsx")
put(inv_cols(c("GULAB-CS-00000001"), `Item Name` = "1000 uL filter tips", `Stock Quantity` = "5", Unit = "BX", `Location Code` = "RM-1", Notes = ""), "inventory/INV_Consumables.xlsx")
put(inv_cols(c("GULAB-AB-00000001"), `Item Name` = "Anti-CD3", `Stock Quantity` = "2", Unit = "EA", `Location Code` = "FRZ-1", Notes = ""), "inventory/INV_Antibodies.xlsx")
put(inv_cols(c("GULAB-KT-00000001"), `Item Name` = "RNA kit", `Stock Quantity` = "1", Unit = "EA", `Location Code` = "FRZ-1", Notes = ""), "inventory/INV_Kits.xlsx")
put(inv_cols(c("GULAB-PR-00000001"), `Item Name` = "GAPDH-F", `Stock Quantity` = "1", Unit = "EA", `Location Code` = "FRZ-1", Notes = ""), "inventory/INV_Primers.xlsx")
put(inv_cols(c("GULAB-PL-00000001"), `Item Name` = "pLKO.1", `Stock Quantity` = "1", Unit = "EA", `Location Code` = "FRZ-1", Notes = ""), "inventory/INV_Plasmids.xlsx")
put(inv_cols(c("GULAB-EQ-00000001"), `Item Name` = "Centrifuge", `Equipment Name` = "Centrifuge", Location = "RM-1", Notes = ""), "inventory/INV_Equipment.xlsx")
for (nm in c("INV_Cell_Lines", "INV_PDX_Models")) {
  f <- file.path(src, paste0(nm, ".xlsx"))
  if (nzchar(src) && file.exists(f)) file.copy(f, file.path(out, "inventory", paste0(nm, ".xlsx")), overwrite = FALSE)
}

put(chr(`Location Code` = c("FRZ-1", "RM-1"), `Location Name` = c("Freezer 1", "Room 1")), "system/Locations.xlsx")
put(chr(`Item Name` = "DMEM medium", `Item Type` = "Reagent"), "system/Item_Info.xlsx")
put(chr(Category = "Reagent", `Field Name` = "Item Name"), "system/Inventory_Field_Definitions.xlsx")
keys <- c(primers = "INV_Primers", plasmids = "INV_Plasmids", antibodies = "INV_Antibodies", cell_lines = "INV_Cell_Lines", pdx = "INV_PDX_Models",
          reagents = "INV_Reagents", kits = "INV_Kits", consumables = "INV_Consumables", equipment = "INV_Equipment", pc = "INV_PC")
put(chr(`Category Key` = names(keys), `Display Name` = c("Primers", "Plasmids", "Antibodies", "Cell Lines", "PDXs", "Reagents", "Kits", "Consumables", "Equipment", "Computers"),
        `Display Order` = as.character(seq_along(keys)), Enabled = "Yes", `Physical Count` = "Yes", `Default Category` = c("Yes", rep("No", length(keys) - 1L))), "system/Workspace_Config.xlsx")
put(chr(`Item ID` = "GULAB-PC-00000001", `Item Name` = "Lab PC", `Form Factor` = "Desktop", `Application Date` = "", `Configuration Summary` = "", `Asset Tag` = "T1", `Assigned User` = "alice", Location = "RM-1"), "inventory/INV_PC.xlsx")
put(chr(`Equipment Name` = "Shared centrifuge", Location = "RM-1"), "reference/Shared_Equipment.xlsx")
put(chr(`Storage Location` = c("FRZ-1", "RM-1"), `Unit` = c("EA", "BX")), "system/ControlTable.xlsx")
put(chr(`Usage ID` = character(), `Item ID` = character()), "workflow/Usage.xlsx")
put(chr(`Disposal ID` = character(), `Item ID` = character()), "workflow/Disposal.xlsx")

# Requisitions: a few historical rows for different statuses.
today <- as.character(Sys.Date())
req <- chr(`Record ID` = sprintf("GULAB-REQ-%08d", 1:6),
  `Request Date` = today, Status = c("Requested", "Requested", "Approved", "Requested", "PO(s) Created", "Needs Info"),
  Requester = c("alice", "bob", "alice", "alice", "bob", "bob"), `Created By` = c("alice", "bob", "alice", "alice", "bob", "bob"),
  `Item Description` = c("Anti-CD3 antibody", "Falcon tubes 50 mL", "DMEM medium 500 mL", "Trypsin EDTA", "Pipette tips", "Mystery reagent"),
  Quantity = c("2", "10", "6", "3", "4", "1"), `Unit of Measure (UOM)` = "EA", `Total Price` = c("400", "100", "180", "90", "120", "50"),
  Project = "2014364", `Request Category` = "Buyer to determine", `Purchase Channel` = "Buyer to determine", `Item Type` = "Goods",
  `Request Type` = "Standard", Priority = "Medium", `ERP Business Unit` = c("", "", "", "", "30000", ""), `ERP Requisition ID` = c("", "", "", "", "9300315999", ""),
  `ERP Line` = c("", "", "", "", "1", ""), `Requisition Originator` = "buyer")
put(req, "workflow/Requisitions.xlsx")
message("Synthetic data written to ", out)
