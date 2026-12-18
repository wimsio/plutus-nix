# Plutus Atlas — User Guide

Plutus Atlas is a browser-based, interactive knowledge graph for exploring the Haskell and Plutus notes in your Obsidian vault.

**Open the application:** [Plutus Atlas](https://plutus-atlas.wims-4826.chatgpt.site)

The site is private. Sign in with the ChatGPT account that has access to it. You do not need to install Obsidian, Haskell, GHC or Cardano software to browse the website.

> **Current version:** Plutus Atlas is a read-only explorer of the uploaded `plutus.zip` snapshot. It lets you navigate, search, copy and download existing notes. It does not create, edit or delete notes directly in the browser, execute Haskell code, or automatically synchronize with your Linux Obsidian vault.

## Contents

- [Obsidian for Linux: download, compression and SHA-256](#obsidian-for-linux-download-compression-and-sha-256)
- [Quick start](#quick-start)
- [Interface overview](#interface-overview)
- [Top navigation](#top-navigation)
- [Explore vault sidebar](#explore-vault-sidebar)
- [Knowledge graph](#knowledge-graph)
- [Display menu](#display-menu)
- [Note directory](#note-directory)
- [Details panel](#details-panel)
- [Keyboard shortcuts](#keyboard-shortcuts)
- [Add modules and update the vault](#add-modules-and-update-the-vault)
- [Troubleshooting](#troubleshooting)

## Obsidian for Linux: download, compression and SHA-256

The Obsidian desktop installer, `Obsidian-1.12.7.AppImage` (approximately 123 MB in the original project), has been removed from the repository. The Plutus Atlas website does not require it. Install Obsidian separately if you want to create or maintain the original vault locally.

### Option A — Download from Obsidian (recommended)

- Official download page: [https://obsidian.md/download](https://obsidian.md/download)
- For the exact version used in the original project, open the [official Obsidian 1.12.7 release](https://github.com/obsidianmd/obsidian-releases/releases/tag/v1.12.7), expand **Assets**, and select `Obsidian-1.12.7.AppImage` for x86-64 Linux. Choose the appropriate ARM64 AppImage instead if your Linux computer uses that architecture.

The main download page may offer a newer version. Use the version-specific release when you need 1.12.7 for reproducibility.

Open a terminal in the download directory and make the AppImage executable:

```bash
cd ~/Downloads
chmod +x Obsidian-1.12.7.AppImage
./Obsidian-1.12.7.AppImage
```

Once Obsidian opens, select **Open folder as vault** and choose your local `plutus` folder.

### Option B — Compress an existing AppImage and generate SHA-256 checksums

GitHub blocks standard Git pushes containing individual files larger than 100 MiB (104,857,600 bytes); browser uploads have a separate 25 MiB limit. See [GitHub's large-file documentation](https://docs.github.com/en/repositories/working-with-files/managing-large-files/about-large-files-on-github).

If you have permission to store or redistribute the binary and need an archived copy, try **XZ (LZMA2)** with its highest compression preset and the extreme option. The instructions below use a stricter target of **less than 100,000,000 bytes (100 MB)** and a single compression thread to favour compression ratio.

AppImage files already contain compressed data, so even maximum XZ compression is **not guaranteed** to reduce this AppImage below 100 MB. The original binary is not included in this repository, and no actual compressed size or SHA-256 digest is asserted here. Run the following commands on the real downloaded file.

**1. Install XZ Utils on Ubuntu/Debian.**

```bash
sudo apt update
sudo apt install xz-utils coreutils
```

**2. Generate a SHA-256 checksum of the original and compress it.**

Run in the directory containing the original AppImage. Use a clean working directory without an existing compressed output file.

```bash
appimage="Obsidian-1.12.7.AppImage"
archive="${appimage}.xz"

sha256sum -- "$appimage" > "${appimage}.sha256"
xz -9e -T1 -k -- "$appimage"

# Record the checksum of the compressed archive.
sha256sum -- "$archive" > "${archive}.sha256"
```

The `-k` flag keeps the original file. The `-9e` option uses the strongest standard XZ preset with extreme compression, trading time and memory for size reduction. The output is `Obsidian-1.12.7.AppImage.xz`.

**3. Check archive integrity and the 100 MB target.**

```bash
xz -t -- "$archive"
sha256sum -c "${archive}.sha256"

size=$(stat -c '%s' -- "$archive")
printf 'Compressed size: %s bytes\n' "$size"

if [ "$size" -lt 100000000 ]; then
    echo "PASS: archive is less than 100 MB."
else
    echo "FAIL: archive is not less than 100 MB."
fi
```

If the result exceeds the chosen size target, do not commit the oversized binary. Prefer the official download link, or use [Git LFS](https://docs.github.com/en/repositories/working-with-files/managing-large-files/about-git-large-file-storage) or GitHub Releases only where permitted. Even an archive below 100 MB may be too large for browser upload; standard Git pushes have different limits.

**4. Verify and extract the archive on another Linux computer.**

Download the compressed archive and both checksum files into a new empty working directory. Then run:

```bash
appimage="Obsidian-1.12.7.AppImage"
archive="${appimage}.xz"

sha256sum -c "${archive}.sha256" &&
    xz -dk -- "$archive" &&
    sha256sum -c "${appimage}.sha256" &&
    chmod +x -- "$appimage"
```

Proceed only if both checksum checks report `OK`. To launch the verified extracted file:

```bash
./Obsidian-1.12.7.AppImage
```

A SHA-256 checksum detects changes relative to the file for which it was generated, but a self-generated checksum alone does not establish that a binary is authentic. Download from Obsidian's official source and compare against an independently trusted publisher-provided digest or signature where available.

**Recommended GitHub practice:** keep the proprietary installer and compressed copies out of the knowledge-vault repository; store your Markdown notes and documentation instead. Add the following entries to your repository's `.gitignore` to prevent accidentally committing the installer binaries:

```gitignore
*.AppImage
*.AppImage.xz
```

## Quick start

1. Open the application using the link above.
2. Select **Graph** in the top navigation.
3. Click **modules** under **Start exploring** in the right-hand Details panel, or find it using the search box.
4. Click **Contexts**, **Plutus.V1.Ledger.Api**, **Haskell** or **PlutusTx.Code** to explore a branch of the vault.
5. Select a graph node to read its note and inspect its outgoing links and backlinks.
6. Select **Focus neighborhood** to display only that note and its directly connected nodes.
7. Click **Show full graph** to return to the wider graph.
8. Select **Notes** if you prefer a searchable list instead of the visual graph.

## Interface overview

| Area | Purpose |
| --- | --- |
| Top navigation | Switch between Graph and Notes, return home or open Help. |
| Explore vault (left) | Search, filter by topic, sort and open files. |
| Knowledge graph / Note directory (centre) | Visualize relationships or browse all matching files. |
| Details (right) | Read notes, navigate related files, view code, download content and inspect the vault summary. |

The imported snapshot contains:

| Item | Count |
| --- | ---: |
| Markdown notes | 69 |
| Unique directed wiki-link pairs | 63 |
| Unresolved link targets | 2 |
| Video attachments | 1 |
| Isolated Markdown notes | 8 |
| Total graph nodes, including unresolved targets and the video | 72 |

An edge represents a wiki link extracted from a note. Topic colours are added by Plutus Atlas for easier navigation; they are not metadata from the Obsidian vault or proof of Haskell module dependencies.

## Top navigation

| Menu item | How to use it |
| --- | --- |
| **PLUTUS ATLAS** (logo) | Return to the main graph, clear the selected node and reset search/topic filters. |
| **Graph** | Open the interactive node-and-edge graph. |
| **Notes** | Open the note directory, with each file's topic and connection count. |
| **plutus.zip** | Identifies the imported source archive. This is a status label, not an upload or import button. |
| **?** (Help) | Open the How to explore dialog, which explains the graph and shortcuts. Close it with the **×** button or Escape. |

## Explore vault sidebar

### Search notes…

Click the search box, type a note title, function name, type name or a fragment of Haskell code. Search is case-insensitive and matches text in both titles and original note contents.

Examples:

- `findOwnInput` — find the function note and other notes mentioning it.
- `ScriptContext` — find related context and script notes.
- `evaluateScriptRestricting` — locate the script evaluation note.
- `CurrencySymbol` — find notes defining or referring to this type.

As you type, the graph and file list show matching results. Press **Enter** to open the first matching item in the current sort order. Press **/** outside a text input to focus search quickly.

### Topics

Choose a topic to display its associated nodes and links. Select **All topics** to remove that topic filter.

| Topic | Colour | Content |
| --- | --- | --- |
| All topics | Grey-blue | All imported files and unresolved targets, subject to any other active filters. |
| Overview | Mint | The `modules` index note. |
| Haskell | Gold | Haskell fundamentals, data modules, operators and examples. |
| Compiled code | Lavender | `PlutusTx.Code`, compiled-code data structures and functions. |
| Ledger contexts | Teal | Ledger transaction data types, script contexts and helper functions. |
| Ledger API | Blue | Ledger API, script validation and evaluation functions. |
| Media | Mauve | The imported video attachment. |

The count next to each topic is its total number of assigned nodes, including unresolved references where applicable. Search and display filters may reduce the number currently visible.

**Reset** clears the search and topic filters, leaves neighborhood focus mode, and restores visibility of isolated notes and unresolved references. It does not reset node positions, node size, labels or link arrows.

### File list

The list changes as you search or select topics.

- Click a file to open it in **Details** and select its graph node.
- A number next to a file indicates how many distinct neighboring nodes it has.
- A file without a displayed number has no connected notes.
- **A–Z / Links:** click to toggle between alphabetical order and number of connections (most connected first).

The file list includes Markdown notes, unresolved references and the video attachment. An unresolved reference has an outline diamond icon; media has a play-style icon.

## Knowledge graph

### Understand the visual elements

| Visual | Meaning |
| --- | --- |
| Small filled circle (Note) | An imported note or other file node. |
| Larger filled circle with a ring (Hub) | A highly connected node; nodes with at least four distinct neighbors have a hub ring. |
| Dashed outline circle (Unresolved) | A referenced note that was not included in the archive. |
| Connecting line | An actual wiki-link relationship. |
| Node with no connecting line | An isolated note or attachment. |
| Brightly highlighted node and edges | The selected or hovered note and its immediate connections. |
| Faded nodes | Notes outside the highlighted neighborhood. |

Node size generally increases with the number of connected neighbors. It does not measure the importance, correctness or execution cost of the note's Haskell code.

The graph counter in the top-left shows the number of **currently visible nodes and links**, not necessarily the full vault totals.

### Graph interactions

| Action | Result |
| --- | --- |
| Hover over a node | See its name, topic and connection count in a tooltip. When no node is selected, its immediate relationships are highlighted. |
| Click a node | Select it, highlight its relationships and open Details. |
| Drag a node | Reposition that individual node without changing its relationships. |
| Drag empty graph space | Pan around the map. |
| Scroll over the graph | Zoom around the pointer. |
| Click empty graph space | Clear the selected node and return to the vault overview. |
| Double-click a node | Enter its focused neighborhood view. |
| Double-click empty space | Fit the currently visible graph to the canvas. |

### Zoom controls (bottom right)

- **+** — Zoom in.
- **−** — Zoom out.
- **⌗ Fit graph** — Fit all currently visible nodes to the available canvas.
- **Percentage** — Indicates zoom relative to the most recent fitted view.

**Fit graph** adjusts the viewing scale and position, but does not move nodes back to their original layout. Use **Display → Reset layout** for that.

### Focus neighborhood (bottom bar)

Select a node, then click **Focus neighborhood**. This displays the selected node and only its directly linked neighbors (one hop, incoming or outgoing), subject to isolated/unresolved visibility settings. Entering focus mode with this button clears search and topic filters.

Click **Show full graph** to leave focus mode. The selected note can remain open in Details, so its connections may still be highlighted. Click empty space or **×** in Details to clear the selection.

The control is disabled until a node has been selected.

## Display menu

In **Graph** view, click **Display** at the upper right of the graph area to open **Graph display**.

| Menu item | Default | Function |
| --- | --- | --- |
| **Show labels** | On | Display node titles. Some overlapping labels may be hidden automatically to keep the graph readable. Selected and hovered nodes can still show their labels. |
| **Isolated notes** | On | Show notes that have no incoming or outgoing wiki links. Turn off to concentrate on connected notes. The standalone media node is not controlled by this checkbox. |
| **Unresolved links** | On | Show references whose target files are missing from the archive. Turn off to browse only existing notes and media. |
| **Link direction** | Off | Show arrowheads indicating which note links to which target. |
| **Node size** | 1.0 | Adjust the displayed size of the graph nodes from 0.7 to 1.8 times the base size. |
| **Reset layout** | — | Restore the original imported node positions and fit the visible graph. |

Click **Display** again or press **Escape** to close the menu. The display menu appears only in Graph view.

## Note directory

Select **Notes** at the top of the application.

| Column | Meaning |
| --- | --- |
| **Note** | The file or unresolved reference name. |
| **Topic** | Its assigned topic group. |
| **Links** | The number of distinct nodes connected to that item. |

Use the same sidebar search, topic selection and sort controls to narrow the directory. Click any row to read the corresponding note in Details.

Select **Graph** again to return to the visual map, fitted to the currently visible nodes.

## Details panel

### Vault overview

When no node is selected, the **Details** panel shows:

- Summary counts for Markdown notes, wiki links, unresolved references and isolated notes.
- **Start exploring:** shortcuts to `modules`, `Contexts`, `Plutus.V1.Ledger.Api`, `Haskell` and `PlutusTx.Code`.
- **Media:** the imported video attachment. Select it to open the video player.

### Selected note

Click a node, file, directory row, or wiki link to view:

- Assigned topic, note name and original file name.
- **Backlinks** count: the number of incoming wiki links.
- **Outgoing** count: the number of outgoing wiki links.
- **Note content:** original text, clickable wiki links, or syntax-highlighted Haskell code where detected.
- **Outgoing links:** notes referred to by this note.
- **Backlinks:** notes that refer to this note.

Click a wiki link in the note or an item under Outgoing links / Backlinks to navigate to its target.

For example, open `Contexts` and follow its wiki links to `1. data` or `2. functions`. Then open `findOwnInput` to read the function and return through its backlinks.

### Note controls

| Control | Function |
| --- | --- |
| **‹ Previous note** | Return to the previous selected note in navigation history. |
| **› Next note** | Move forward through your note navigation history. |
| **× Clear selection** | Close the selected note, leave neighborhood focus and restore the vault overview. |
| **Copy** (code panel) | Copy the original note text, including the Haskell code and any wiki-link markup. |
| **Copy original** | Copy the original Markdown note text to the clipboard. |
| **Download .md** | Download the selected note as its original Markdown file. |
| Video player controls | Play, pause, seek and adjust playback using the browser's available video controls. |
| **Download video** | Save the imported video attachment. |

Previous and Next are disabled when there is no corresponding navigation history. Copy and download options are available only for files that actually exist. Empty notes show an empty-note message; unresolved references show a missing-file message.

On smaller screens, Details opens as a panel over the graph when you select a note. Use **×** to close it. The desktop layout is recommended for exploring large graphs.

## Keyboard shortcuts

| Shortcut | Action |
| --- | --- |
| **/** | Focus the search field (when not already typing in a text input). |
| **Enter** in search | Open the first matching file in the current sorting order. |
| **Escape** | Close the Help dialog or Display menu, clear the selected note, or reset a search, depending on the current state. |
| **+** or **=** | Zoom in when the graph canvas has keyboard focus. |
| **−** | Zoom out when the graph canvas has keyboard focus. |
| **0** | Fit the graph when the graph canvas has keyboard focus. |
| **Tab / Shift+Tab** | Move keyboard focus through available controls. |

## Add modules and update the vault

### 1. Create notes in Obsidian on Linux

Open the original local Plutus vault in Obsidian. Create new Markdown notes for the modules, types or functions you want to document.

Example:

```text
plutus/
├── modules.md
├── Plutus.V3.Ledger.Api.md
├── Plutus.V3.Ledger.Contexts.md
├── PlutusTx.Builtins.md
├── PlutusTx.Prelude.md
└── V3 ScriptContext.md
```

### 2. Connect the new modules

Open `modules.md` in Obsidian. Preserve its existing links, and add the new links at the end.

```markdown
## Plutus V3

- [[Plutus.V3.Ledger.Api]]
- [[Plutus.V3.Ledger.Contexts]]
- [[PlutusTx.Builtins]]
- [[PlutusTx.Prelude]]
```

Inside `Plutus.V3.Ledger.Contexts.md`, you could add:

```markdown
# Plutus V3 Ledger Contexts

My notes on transaction context and validation.

## Data types

- [[V3 ScriptContext]]
```

Then write your own documentation, verified Haskell code examples and links inside `V3 ScriptContext.md`.

The module names in this example are illustrative note titles, not a verified list of the current Plutus library exports. Check your target Plutus package's documentation when documenting actual APIs.

### 3. Use wiki links consistently

Use the exact target note name, without the `.md` suffix:

```markdown
[[V3 ScriptContext]]
[[Plutus.V3.Ledger.Contexts|Ledger contexts]]
```

The second example uses a readable link alias. A matching target note must exist to avoid an unresolved reference.

Avoid duplicate file basenames, unmatched square brackets, and links to notes that do not exist. The current import is based on note filenames and wiki links, not on inferred imports or Haskell symbol references.

### 4. Export the updated vault

After saving your changes in Obsidian, archive the vault from its parent directory. For example, if your vault folder is named `plutus`:

```bash
cd /path/to/parent-directory
zip -r plutus-updated.zip plutus
```

Replace the example path with your real Linux directory. If the ZIP already exists, choose a new filename to avoid including stale entries.

Only include content you want available on your private website. Never include wallet seeds, signing keys, credentials or other secrets in the vault export.

### 5. Refresh the web application

The current version has **no in-browser Create module, Edit note, Import ZIP or automatic synchronization feature**.

To refresh it:

1. Upload the new ZIP to the existing Plutus Atlas ChatGPT conversation.
2. Request: “Update my existing Plutus Atlas website with this updated Obsidian vault. Preserve the graph and all existing explorer features.”
3. After the updated site has been published, reopen or refresh the website and check that the new module names and links appear.

A browser refresh alone will not import local Obsidian changes. The site's static data needs to be rebuilt and republished from the new archive. Support for additional attachment formats and folder structures may require an importer update.

## Troubleshooting

| Problem | Solution |
| --- | --- |
| Cannot access the website | Sign in with the account granted access to the private site. |
| No matching nodes | Clear the search or choose **Reset** / **Clear filters**. |
| A note is not visible | Select **All topics**, clear search and enable Isolated notes and Unresolved links in Display. |
| Most nodes appear faded | Clear the selected node by clicking empty space or **×**. |
| Only a few nodes appear | Click **Show full graph** if neighborhood mode is active, then reset other filters if necessary. |
| Graph is off-screen | Click **Fit graph**. |
| Node positions have been moved | Choose **Display → Reset layout**. |
| Some labels are missing | Zoom in, hover over the node, or verify that Show labels is enabled. Labels may be suppressed to avoid overlaps. |
| CompiledCode or CompiledCodeIn is unresolved | Those target notes are missing from the uploaded archive. Add the corresponding notes in Obsidian and request a refreshed publication. |
| A note has no body | The original Markdown file is empty. Add content to the local note if required. |
| Newly created Obsidian notes are not visible | Export and upload the updated vault, then request a site refresh. |
| Haskell snippet fails to compile | Atlas is a documentation browser, not a compiler or validator. Run and verify code in your own Haskell/Plutus development environment. |
| Changes to graph layout disappear after refresh | Graph positioning, filters and navigation history are session state; they are not saved to the vault or persisted across page reloads. |

