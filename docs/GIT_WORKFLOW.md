# GuLab Inventory - Git workflow

Git tracks the **application code** (app.R, R/, www/, scripts, docs). It never tracks `data/`, `backups/` or logs:
those hold live inventory, requisitions, funding and login (PIN) data. Data protection is the online backup
(`tools\Backup_GuLab_Online.bat`, daily at 20:00 + daily snapshots), not Git.

## First time
1. Install Git for Windows (`winget install --id Git.Git -e`).
2. Nothing else to do: the first time you use `GuLab_Admin.bat` option 6 (Release) or 7 (Save a checkpoint) it creates the repository and the first commit.

## Every change
- Run `GuLab_Admin.bat`, option 7 (Save a checkpoint), type a short message ("Fix delivery follow-up card"). One commit per fix.
- See history:  `git log --oneline`     Compare a file:  `git diff HEAD~1 -- R/module_requisitions.R`
- Undo an uncommitted edit to one file:  `git checkout -- R/module_requisitions.R`
- Go back to a release (read-only look):  `git checkout v1.0.0`   then   `git checkout main`

## Releasing a new version
1. Run `GuLab_Admin.bat`, option 6 (Release a new version) and type one line about what changed.
2. It updates VERSION, adds the entry to CHANGELOG.md, commits to Git and tags the release (for example v1.3.0).
3. Restart GuLab and press Ctrl+F5 in the browser.
4. Only deploy tagged versions to the shared PC. Back up data first (the online backup already does this daily).

Versioning: 1.0.0 = first lab release; 1.0.x = bug fixes; 1.1.0 = new features; 2.0.0 = big changes.

## Off-machine copy of the code (recommended)
Create a bare repository on the NAS once, then push to it:
```
git init --bare "\\your-nas\share\APP_backup\GuLab_git.git"
git remote add nas "\\your-nas\share\APP_backup\GuLab_git.git"
git push nas main --tags
```
Saving a checkpoint (option 7) then pushes automatically. If Git complains about "dubious ownership" on the share, run:
`git config --global --add safe.directory "*"`

## Restoring the code on a new PC
`git clone "\\your-nas\share\APP_backup\GuLab_git.git" C:\GuLab\app`, then restore data from the online backup.
