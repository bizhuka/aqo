# AQO "Compare & rollback": instructions for Claude (desktop app, computer use)

You are making a short product presentation of the **Compare & rollback** feature of AQO
(ABAP quick options) in SAP GUI. You work through **computer use** on the user's Windows PC.

The result is **two slide decks with the same pictures**:

* `AQO_Compare_EN.pptx`, with English slide texts and English speaker notes (`script_en.md`)
* `AQO_Compare_RU.pptx`, with Russian slide texts and Russian speaker notes (`script_ru.md`)

Files in this folder:

| File | What it is |
|---|---|
| `CLAUDE_APP_INSTRUCTIONS.md` | This file: how to work |
| `script_en.md` / `script_ru.md` | Plot of the deck: slides, what to show, slide text and narration (transcription) |
| `capture.ps1` | Saves a screenshot of the active window to `screenshots\<name>.png` |

## 0. Before you start (ask the user, do not guess)

Ask the user for anything below that is not clear yet:

1. **SAP system and client** where to work. The user is already logged on, so never type a password.
2. **Option to show**. The default is package `$TMP`, option `STRUCT_OPT` (demo option of program
   `ZAQO_TESTER`). It has the fields `ALT_LAND_TEXT` (table with nested table `EMAILS`), `T002_TAB`,
   `SUM2` and `DUE_DATE`.
3. **RFC destination** of the second system for "Compare with system" (SM59 name).
4. **Folder** for the screenshots and the decks. The default is `docs\presentation` of the local AQO
   clone; `capture.ps1` lies there.

## 1. Safety rules (important)

* **Read only.** Never press **Save** in the AQO editor. Never confirm **Restore version** or
  **Take remote value**: only open their confirmation popups for the picture, then press **No / Cancel**.
* When you leave the editor and SAP asks whether to save changes, answer **No**.
* Do not open SM59 technical settings for a picture, because host names must not appear on slides.
* Do not show passwords or logon screens. If a screenshot shows real user IDs (columns
  *User (current)* / *User (remote)*), hide these columns first: right click on the column header,
  then *Hide*. Or tell the user, who decides.
* If something looks different from the plot (missing button, error message, dump), stop and ask
  the user. Do not try to "fix" anything in SAP.

## 2. How to take a screenshot

1. Bring the window or popup you want to the front in SAP GUI.
   * Maximize the main SAP window once at the beginning.
   * Make popups large enough to show the important columns. Drag the corner if needed.
2. Press `Win+R` and type the line below. Use the real path of `capture.ps1` and the file name
   from the plot:
   ```
   powershell -WindowStyle Hidden -ExecutionPolicy Bypass -File "C:\...\docs\presentation\capture.ps1" -Name 05_compare_versions
   ```
3. Press `Enter`. The Run dialog closes, SAP GUI gets the focus back, and after 2 seconds the
   **active window** is saved to `screenshots\05_compare_versions.png`.
   * Popups are separate windows, so you get only the popup. That is what we want.
   * For the whole screen, add `-FullScreen`.
4. Check the result. Open the PNG or look at the folder, and retake the picture if it is cut or
   shows the wrong window.

Keep the file names from the plot (`03_field_settings.png` … `11_restore_confirm.png`; the number is
the slide number), because both decks use the same pictures.

## 3. Navigation hints (SAP GUI)

* Start transaction **`ZAQO`** (or `ZAQO_EDITOR_OLD`) in the command field, then press `Enter`.
* Open the option `$TMP` / `STRUCT_OPT` with the option tree or the open function of the editor.
  If you cannot find it, ask the user.
* Tabs of the editor: **Edit data**, **Field settings**, **General info**, **Transport**,
  **Usage in code**, **Attachments**.
* **Field settings**: the column **View logs** has a clickable icon per field, which opens
  *View logs of <FIELD>* with the versions (newest on top).
  * Popup toolbar: **Compare**, **Compare with system**, **Restore version**.
  * Select 2 rows with `Ctrl` + click on the row buttons at the left edge.
* Compare popup toolbar: **Only differences: ON/OFF**, plus counters like "1 changed", "19 inserted".
  * Grid title: `<FIELD>: <old> <-> <new>`.
  * Middle column `---`: the compare icon. It is underlined (clickable) only where there is
    something deeper to compare.
  * Underlined value cells (nested tables, ranges, long texts) open the value itself.
* **Transport** tab: button **Compare with system** compares the whole option field by field.
  * Rows: yellow = values differ, no colour = equal.

## 4. Building the decks

Build one deck per language from the same screenshots, 16:9, simple and clean:

* **Slide layout.** Title on top and the screenshot as large as possible.
  * Add at most 3 short bullets (slide text from the script).
  * Add simple callouts (rectangle or arrow) on the places named in the script.
* **Speaker notes.** Put the *Narration* text of the slide into the speaker notes, word for word.
  This is the transcription for the voice over.
* Title slide and summary slide: no screenshot, or the best "hero" picture (`05_compare_versions.png`).
* Use the Russian texts only in the RU deck. Keep SAP UI names in English in both decks
  (*Compare*, *Only differences*), because the SAP GUI is in English.
* Save both decks to the folder from step 0. Tell the user the full paths, and list the
  screenshots that are missing or that you are not sure about.

If the app offers its own slide deck format, you may use it, but still deliver the `.pptx` files.

## 5. Checklist before you finish

- [ ] All screenshots from the plot exist (or the user agreed to skip them)
- [ ] No passwords, host names or personal user IDs on the slides
- [ ] Nothing was saved in SAP (no Save, no Restore, no Take remote value)
- [ ] EN and RU decks have the same slide order and the same pictures
- [ ] Speaker notes contain the narration of every slide
