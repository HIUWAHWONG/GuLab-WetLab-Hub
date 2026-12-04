<!-- gulab-help-v3 -->
# Help for inventory managers (Inventory_Manager)

You manage inventory, purchasing, funding projects, stock counts and disposal. You do not have access to Settings.

## Getting started

- Sign in with your COH account name and 6-digit PIN (activate on first use).
- Daily work is on Requisitions, Funding Projects and Stock Count; the Dashboard shows what needs attention.

## Requisitions

- **Dashboard cards** list open requests, requests that need follow-up and items about to expire. Click a card to open the matching list.
- Select a request to open its drawer: edit main details, change status, record order date, expected delivery, received date and PO number, and add notes.
- **Files** in the drawer shows the request folder: list, download and upload quotes, invoices and packing slips. **Create folder** makes it if missing.
- When items arrive, choose **Add to inventory** in the drawer to add the received quantity to an existing or new inventory item.
- **Order again** copies a past request.

## Sync with ERP

One button does the whole update.

1. Choose **Sync with ERP**, then **Open ERP** and sign in to ERP in the window that opens.
2. Choose **Read ERP updates**. GuLab reads your orders, project numbers and PO numbers. Requisitions that are past the PO stage and still have no PO number are looked up even when ERP does not list them on the orders page; finished, cancelled and already-filled ones are skipped.
3. Review the single list of changes. Use **Select new / changes** or tick rows by hand; items can be added or removed.
4. Choose **Apply selected changes**. Nothing is saved until you do.

> **Auto-save PO numbers:** when this box is ticked (the default), PO numbers that are still blank are saved straight after the read and listed in the summary. Existing PO numbers are never changed, and each automatic save is written to the Audit Log. Untick the box if you want to review them first.

> **Tip:** You can run **Read ERP updates** as often as you like; it only reads, and nothing changes until you apply.

Other buttons: **ERP window** brings the ERP browser forward, **Orders page** returns to the order list, **Reconnect** re-attaches after a timeout, **Paste / PDF** reads a copied page or PDF instead, **Clear** resets the read and **Disconnect** closes the ERP browser. If **Enable browser** appears, ask an administrator to install the browser component.

## Funding Projects

**Add project** and **Edit selected project** maintain budgets. Totals are fulfilled plus pending (cancelled excluded). Dashboard shows projects close to or over their limit.

## Protocols

Open **Protocols** under LAB PROCEDURES to read, import and manage procedures.

1. **Import Word file**: choose the .docx, give it a title and category, and add the NAS path as a reference. The protocol becomes a Draft with the next number (GL-PRO-003...). The Word file itself is never changed.
2. Open the protocol and choose **Record review** once you have read it against the lab procedure. A Super Admin then chooses **Approve**.
3. For a change, choose **New version** and pick the updated Word file. The new version is a Draft; the old approved version stays in use until the new one is approved.
4. **Edit details** changes the title, category, owner or reference path. **Retire** marks a protocol as no longer in use.

> **Note:** Importing needs Pandoc on the PC that runs GuLab. If it says Pandoc was not found, put pandoc.exe in the app's tools\pandoc folder.

## Stock Count

Choose a category, download the Excel template, fill in counted quantities and upload it. GuLab validates and previews the counts; choose **Apply Validated Counts** to write them. Receipts, consumption and count gains are recorded in the stock ledger.

## Inventory, Disposal and Reports

You can edit inventory like an editor (double-click a cell, **Full Edit**, **Add**), use **Disposal** and download **Reports**.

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
