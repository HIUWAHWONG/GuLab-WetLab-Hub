<!-- gulab-help-v3 -->
# Help for administrators (Super_Admin)

You can use every page, manage people and roles, and run the system. Everything in the manager help also applies to you; this page covers the administrator parts.

## Daily use

- Start GuLab with **START_HERE_GuLab_Inventory.bat** on the shared computer and keep its window open. Colleagues open the address it shows (for example http://your-lab-pc).
- For automatic start after reboot, run **GuLab_Admin.bat** and choose the keep-running option.

## Users and roles

1. Open **Settings > Users** and add each person with their account name (for example their institution login), a role and status Active.
2. The person opens GuLab and chooses **Activate your account** to create their own PIN. You never see or set PINs.
3. **Reset Login** removes someone's PIN so they can activate again; their role and status stay.
4. **Roles & permissions** shows what each role may do (Yes / No per permission). Built-in roles: Super_Admin, Inventory_Manager, Inventory_Editor and Lab_User.
5. Set a person to Inactive to block access without deleting their history.

> **Tip:** Give people the lowest role that lets them do their job; most lab members only need Lab_User.

## Settings

| Area | Use it to |
| --- | --- |
| Users & access > Users | Add lab members and set their roles |
| Users & access > Roles & permissions | Choose what each role can view or manage |
| Lab setup > Locations | Maintain storage location codes and names |
| Lab setup > Controlled lists | Edit dropdown lists such as units, status and suppliers |
| Lab setup > Inventory Setup | Choose which inventory categories show and their order |
| ERP | ERP connection options |
| Data & backup | Manual snapshots, restore, backups and downloads |
| System > Audit log | Review who changed what; download as CSV |
| System > Update history | See what changed in each version |
| System > Update | Install a new version from an update package |

**Location Cleanup** previews and bulk-replaces old location codes after a full snapshot is taken.

## Protocols

Open **Protocols** under LAB PROCEDURES to read, import and manage procedures.

1. **Import Word file**: choose the .docx, give it a title and category, and add the NAS path as a reference. The protocol becomes a Draft with the next number (GL-PRO-003...). The Word file itself is never changed.
2. Open the protocol and choose **Record review** once you have read it against the lab procedure. A Super Admin then chooses **Approve**.
3. For a change, choose **New version** and pick the updated Word file. The new version is a Draft; the old approved version stays in use until the new one is approved.
4. **Edit details** changes the title, category, owner or reference path. **Retire** marks a protocol as no longer in use.

> **Note:** Importing needs Pandoc on the PC that runs GuLab. If it says Pandoc was not found, put pandoc.exe in the app's tools\pandoc folder.

## Installing an update (Settings > System > Update)

New versions arrive as an update package (a .zip). Open **Settings > System > Update**, choose the package and check the summary, then choose **Install update** and **Restart GuLab now**.

- Data, logs and backups are never changed. The current program files are saved first under backups\app_versions.
- **Go back to version x** restores the saved files if something is wrong.
- A package must have a higher version number than the installed one.

## Backups

- GuLab makes one backup per module per day before the first change, plus daily snapshots.
- A scheduled task copies data to the NAS every evening; use **GuLab_Admin.bat > backup now** before or after large changes.

## Administrator menu (GuLab_Admin.bat)

One menu does everything: **1** Status, **2** Start, **3** Stop, **4** Repair (clears a stuck copy and starts again), **5** Back up now, **6** Release a new version, **7** Save a checkpoint, **8** Keep GuLab running (auto-start, watchdog, daily backup, no sleep), **9** ERP auto-login, **A** Self-test, **B** Addresses, **C** Open folder, **D** Folder links. Git is set up automatically the first time you use 6 or 7.

## Releasing a new version

Release when a set of changes has been applied and tested, so everyone can see what is new and you can always go back to a known version.

**Version numbers** look like 1.2.3 (major.minor.fix):

| Type | Choose it when | Example |
| --- | --- | --- |
| 1 Fix or small change | A bug fix, wording or layout tweak | 1.2.3 to 1.2.4 |
| 2 New feature | A new page, button or workflow | 1.2.3 to 1.3.0 |
| 3 Major release | A big redesign or data change everyone must notice | 1.2.3 to 2.0.0 |

**Steps**

1. Apply and test the change: restart GuLab, open the pages you changed, and run the self-test (GuLab_Admin.bat, option A; it should show 3 PASS).
2. Optional but wise: GuLab_Admin.bat, option 5 (back up now).
3. Double-click **GuLab_Admin.bat** and press **6** (Release a new version). The window shows the current version.
4. Press **1**, **2** or **3** for the type of release.
5. Type one plain-language line about what changed, for example `Requisitions: PO numbers are now read automatically`, and press Enter. This line appears in What's new for everyone. Leaving it empty cancels the release.
6. GuLab then updates the **VERSION** file, adds a dated entry at the top of **CHANGELOG.md**, saves everything to Git and tags it (for example v1.3.0). If a NAS remote is set up, it is pushed there too.
7. Restart GuLab (close the GuLab window and start it again), then press Ctrl+F5 in the browser. The sidebar shows the new version and What's new lists your line as Current.

> **Tip:** Git is set up automatically the first time you release or save a checkpoint. Without Git the version number and history still update, but no Git tag is made. Option 7 (save a checkpoint) stores a Git snapshot without changing the version.

**Fixing a mistake**

- Wrong wording in What's new: open CHANGELOG.md in a text editor, correct the line and refresh the page.
- Need an older version: the tags (v1.1.0, v1.2.0 ...) are listed in Git; see `docs\GIT_WORKFLOW.md` for how to go back.

## Deleting requests

Only Super Admin can delete requests. Use it for test records, duplicates or entries made by mistake.

- **One request:** open the request and choose **Delete request**, then confirm.
- **Many requests:** on the Requisitions page choose **Delete...** next to Refresh. Search to narrow the list, click rows to select (Ctrl or Shift for several) or choose **Select all shown**, type `DELETE` in the box and choose **Delete selected**.
- Every deleted request is written to the Audit Log (action Delete Request), and a CSV copy of the deleted rows is saved in `backups\deleted_requisitions`, so a deletion can be recovered by hand.
- The request folder and its files are not deleted. Project totals update because the request no longer exists.

> **Tip:** If you are unsure, change the status to Canceled instead; canceled requests stay in the history but do not count toward budgets.

## Moving or renaming the app folder

1. GuLab_Admin.bat, option 3 (Stop).
2. Rename or move the folder. The data lives in its own folder and is not affected.
3. Open GuLab_Admin.bat from the new place and choose option 8 (Keep GuLab running), so the scheduled tasks point to the new folder.
4. Option 1 (Status) should show OK for both scheduled tasks.

## Editing this help

The help pages are plain text files in `docs\help\`, one per role (for example `Lab_User.md`). Edit them in any text editor; sections start with `##`. A custom role without its own file sees the Lab_User help.

## Help for other roles

Use the role buttons at the top of this page to read what each role sees.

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
