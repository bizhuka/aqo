# AQO "Compare & rollback": plot and narration (English)

Audience: SAP developers, functional consultants and key users who maintain AQO options.
Length: about 4 minutes, 13 slides. Demo option: `$TMP` / `STRUCT_OPT`.

Each slide has these parts:
* **Screenshot**: the file name in `screenshots\`.
* **How to get it**: the steps in SAP GUI.
* **Slide text**: the words on the slide.
* **Callouts**: what to mark on the picture.
* **Narration**: the speaker notes, i.e. the transcription for the voice over.

---

## 1. Title

* **Screenshot:** none (or `05_compare_versions.png` as background)
* **Slide text:** **AQO: compare & rollback of option values.** See what changed, where it changed,
  and get it back.
* **Narration:**
  > AQO options hold settings that change much more often than code. In this short demo we show how
  > to see exactly what changed in an option, compare it with another system, and roll a value back.

## 2. The problem

* **Screenshot:** none
* **Slide text:**
  * Options change in DEV, QAS and PRD by different people
  * "What was the value last month?" and "Why does QAS behave differently?"
  * The new compare tools answer both questions in two clicks
* **Narration:**
  > Options are edited directly in each system and by different people. Sooner or later someone asks:
  > what was the value before, and why does the test system behave differently from production?
  > Until now you had to export and compare manually. Now it is built into the editor.

## 3. Field settings and the change log

* **Screenshot:** `03_field_settings.png`
* **How to get it:** transaction `ZAQO`, open `$TMP` / `STRUCT_OPT`, tab **Field settings**.
* **Slide text:** Every field keeps its history. Click **View logs**.
* **Callouts:** the **View logs** column.
* **Narration:**
  > Here is our demo option in the editor. On the Field settings tab every field has a View logs icon.
  > AQO stores every saved value of a field as a version, together with the date and the user.

## 4. Versions of a field

* **Screenshot:** `04_history.png`
* **How to get it:** click **View logs** of `ALT_LAND_TEXT`. Select the 2 newest rows (`Ctrl` + click
  on the row buttons).
* **Slide text:** Pick two versions. **Compare**, **Compare with system** and **Restore version** are
  right in the toolbar.
* **Callouts:** the 2 selected rows; the 3 toolbar buttons.
* **Narration:**
  > The log shows all versions of the field, newest on top. We select two of them and press Compare.
  > Next to it you see Compare with system and Restore version; we will come back to both.

## 5. Side by side diff

* **Screenshot:** `05_compare_versions.png`
* **How to get it:** press **Compare** with 2 rows selected. Make the popup large.
* **Slide text:**
  * Rows are matched like in a text diff
  * Green = inserted, red = deleted, yellow = changed
  * Only the cells that really differ are bold
* **Callouts:** grid title (field: old <-> new); counters in the toolbar; one green, one yellow row.
* **Narration:**
  > The old version is on the left and the new one on the right. Rows are matched like in a text
  > compare tool. New rows are green, deleted rows red, and changed rows yellow, where only the cells
  > that really differ are bold. The title tells you what is compared, and the toolbar counts the
  > changes.

## 6. Only differences

* **Screenshot:** `06a_only_diff_off.png` and `06b_only_diff_on.png` (two pictures on one slide)
* **How to get it:** in the same popup, take a picture with the toggle **OFF**, press it, then take a
  picture with **ON**.
* **Slide text:** **Only differences: ON** hides equal rows and equal columns. The setting is
  remembered for the next popups.
* **Callouts:** the toggle button in both states.
* **Narration:**
  > Big tables are hard to read. One click on Only differences hides all rows and all columns
  > that are equal on both sides, so you see just what changed. The switch remembers its state.

## 7. Drill down into nested values

* **Screenshot:** `07_drill_down.png` (optional second picture `07b_row_details.png`)
* **How to get it:** click the underlined compare icon in the middle column `---` of a yellow row.
  * If only a nested table such as `EMAILS` changed, its comparison opens directly.
  * If several cells changed, the *row details* open first (one line per field).
  * Click the icon again on the nested field.
* **Slide text:**
  * Click the compare icon to go one level deeper: nested tables, ranges, texts word by word
  * Simple values need no extra click; the icon is not clickable there
* **Callouts:** the clicked icon; the popup title path (`Compare … / #12 / EMAILS`).
* **Narration:**
  > Option values can be tables inside tables. The compare icon takes you one level deeper. A nested
  > table is compared row by row, and a long text word by word. The path in the title shows where you
  > are. Where there is nothing deeper, the icon is not clickable, so you never land on an empty screen.

## 8. Open a value

* **Screenshot:** `08_cell_value.png`
* **How to get it:** click an underlined value cell (for example `EMAILS` or a range column) in the
  compare popup. A read-only popup with the table or range opens.
* **Slide text:** Underlined cells open the value itself, read only: a range, a table or a memo text.
* **Callouts:** the underlined cell and the opened popup.
* **Narration:**
  > Sometimes you just want to look at one value. Underlined cells open it in the same viewer that the
  > editor uses: a range as a select-option, a table as a list, a text in a text editor. Everything is
  > read only.

## 9. Compare with another system

* **Screenshot:** `09a_rfc_dest.png` and `09b_remote_diff.png`
* **How to get it:** in **View logs of ALT_LAND_TEXT** press **Compare with system**, enter the RFC
  destination (picture), press `Enter`, and take a picture of the result.
* **Slide text:**
  * Same field, other system, via RFC
  * Remote value on the left, current system on the right
  * Rows with the same key stay side by side even if their details differ
* **Callouts:** destination field; grid title "Remote … <-> Current system"; an inserted row at the top.
* **Narration:**
  > Now the question "why is QAS different?". Compare with system reads the same field from another
  > system over RFC. Rows are matched by their key, so a country that exists only here is shown as
  > inserted, and all other rows stay aligned. Only the cells that differ are highlighted.

## 10. Compare the whole option

* **Screenshot:** `10_option_compare.png`
* **How to get it:** close the popups, go to tab **Transport**, press **Compare with system**, enter the
  same destination. Turn **Only differences** OFF for this picture so that equal fields are visible too.
* **Slide text:**
  * Field by field overview of the whole option
  * Yellow = values differ, no colour = equal
  * **Compare** opens the diff of a field; **Take remote value** copies selected fields
* **Callouts:** a yellow row; a row without colour; the Compare column; the Take remote value button.
* **Narration:**
  > For the whole option, use the Transport tab. You get one line per field: yellow where the values
  > differ, no colour where they are the same. From here you open the diff of any field, or copy
  > selected remote values into the current option.

## 11. Rollback

* **Screenshot:** `11_restore_confirm.png`
* **How to get it:** **Field settings**, then **View logs** of a field, select **one** older version, press
  **Restore version**, and take a picture of the confirmation popup. Then press **No / Cancel**.
* **Slide text:** **Restore version** puts an old value back into the editor. Nothing changes until
  you save the option.
* **Callouts:** the confirmation question.
* **Narration:**
  > Found the mistake? Select the old version and press Restore version. The value goes back into
  > the editor, and you still decide whether to save it. Saving creates a new version, so even a
  > rollback stays in the history.

## 12. DEV, QAS and PRD

* **Screenshot:** none (diagram: three systems with "Compare with system" between them)
* **Slide text:**
  * DEV: options are designed and tried
  * QAS: tested with real scenarios
  * PRD: users work with these values
  * Any pair of systems, in any direction: one field or the whole option
* **Narration:**
  > The same option lives in development, quality and production, and each copy can drift. Open the
  > option in any of them, press Compare with system, choose another system, and you see at once what
  > is different between DEV, QAS and PRD.

## 13. Summary

* **Screenshot:** none (or `09b_remote_diff.png`)
* **Slide text:**
  * Versions of every field, compare any two
  * Readable diff: only differences, drill down, open values
  * Compare with other systems, field or whole option
  * Safe rollback through the editor
* **Narration:**
  > To sum up: every field has a history, any two versions can be compared, values can be checked
  > against other systems, and a rollback is two clicks away. Thank you for watching.
