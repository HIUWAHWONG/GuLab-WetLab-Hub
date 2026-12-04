<!-- gulab-help-v3 -->
# Help for inventory editors (Inventory_Editor)

You can edit inventory and asset records, dispose of items and view reports. You can view requisitions and funding projects, but not change them.

## Getting started

- Sign in with your COH account name and 6-digit PIN. First time: choose **Activate your account** and create the PIN.
- Forgot your PIN? An administrator resets your login and you activate again.

## Find and edit items

- Use the top search box to search all inventory; use the box above a table to filter the current category.
- **Edit in the table:** double-click a cell, type the new value and press Enter. A short **Saved** confirms it. `Item ID`, `Legacy ID` and `Updated Time` are locked.
- **Full Edit** opens the whole record for several fields, dates and long text.
- **Add** creates a record. IDs are generated for you and never reused.
- **Location Code** is free text made of letters, numbers, period, backslash and hyphen. Use the same code as in Storage Locations.
- If someone else changed the same file, GuLab asks you to **Refresh** first so nothing is overwritten.

> **Tip:** Press Enter to save an inline edit and Esc to cancel it.

## Locations and Lab Equipment

**Locations** lists what is in each storage location. **Lab Equipment** and **Computers** (ASSETS) hold equipment and PC records; you can add and edit them.

## Protocols

Open **Protocols** under LAB PROCEDURES to read, import and manage procedures.

1. **Import Word file**: choose the .docx, give it a title and category, and add the NAS path as a reference. The protocol becomes a Draft with the next number (GL-PRO-003...). The Word file itself is never changed.
2. Open the protocol and choose **Record review** once you have read it against the lab procedure. A Super Admin then chooses **Approve**.
3. For a change, choose **New version** and pick the updated Word file. The new version is a Draft; the old approved version stays in use until the new one is approved.
4. **Edit details** changes the title, category, owner or reference path. **Retire** marks a protocol as no longer in use.

> **Note:** Importing needs Pandoc on the PC that runs GuLab. If it says Pandoc was not found, put pandoc.exe in the app's tools\pandoc folder.

## Disposal

Open **Disposal**, choose **Add disposal**, pick the item and record the reason and date. Disposal is kept in the history.

## Reports and requests

- **Reports** gives inventory summaries and the funding summary; you can download them.
- **Requisitions** and **Funding Projects** are read-only for your role.

## Safety net

Every change is written to the audit history and GuLab makes a daily backup before the first change of the day. Ask an administrator to restore data if something was changed by mistake.

## Notification bell

The bell in the top bar shows what needs your attention and what other people changed recently. A red number means something is new; open the bell, click an item to go to its page, and close the bell to mark everything as read.

## Search everything, and liquid nitrogen tanks

- **Items** opens on **All categories**: one search across primers, plasmids, antibodies, cell lines, reagents, kits, consumables and equipment. Double-click a result to open it in its own category. Pick a category to search only inside it.
- **Locations** search also finds the locations that hold a matching item (the *Matching items* column shows how many).
- Every record has a **Category** (filled automatically) and a **Location Detail** (the box, rack or slot inside the Location Code).
- **Liquid Nitrogen Tank 1 / 2** (sidebar, LIQUID NITROGEN): every vial has an address **Rack - Box - Slot** (a box has 81 slots; Box 1 is the top box of the rack). The page opens on the **Box map**: click a rack on the tank picture, then a box, to see its 81 slots. Click one or more slots to select them (a tick appears), then use **Take out** (filled slots) or **Put in** (empty slots) at the top right. Double-click a slot to see or edit it. The **List** tab shows the same vials as a list by item: tap **Take out** / **Put in** at the end of a row, or double-click a row to see all its positions. Use *Item not listed?* for something that is not in the inventory. A wrong entry? Tap **Undo** in the message that appears, or double-click it in **Activity**. Tick *I'll bring it back* only for items that return; they wait in **Out now** until you tap **Put back**.
- **Find** (sidebar, and the search box on the Dashboard): one search for every item in the lab (equipment and computers excluded). The **Locations** button opens a list of storage locations; double-click one to see everything stored in it. Items stored in a tank have an **Open in Tank 1 / 2** button that jumps straight to them.
- **Tank care** tab: anyone can **Report a problem** or **Log level / refill**. Admins add maintenance (service, cleaning, alarm test...), set the next due date, resolve alerts and change the rack / level setup under **Tank setup**. Open alerts show at the top of the tank page and in the bell for admins.

## Protocol files

- Open a protocol to see its **Files in the protocol folder**. **View** opens a Word, PDF, image, text or Excel file in a window; use **Next / Previous** to go through the folder.
- The side panel shows who wrote, reviewed and approved the version, and the **Record review** or **Approve** button when it is your turn.
