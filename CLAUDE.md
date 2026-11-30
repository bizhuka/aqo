# CLAUDE.md — AQO (ABAP Quick Options)

Context file for continuing work on this repository. Read it fully before changing code.

## 1. What the project is

AQO is an ABAP library + SAP GUI editor for "application options": instead of Z-tables,
SM30 views or STVARV, a developer declares a structure (or class attributes) in code and calls

```abap
zcl_aqo_option=>create( iv_package_id = '$TMP'
                        iv_option_id  = 'Main options'
                        ir_data       = REF #( ms_opt ) ).   " or io_data = me
```

The values (parameters, ranges, memo strings, nested tables) are stored in DB and maintained
by users in transaction `ZAQO_EDITOR_OLD` (viewer: `ZAQO_VIEWER_OLD`, also `ZAQO`).
Docs: https://bizhuka.github.io/aqo . Repo is serialized with **abapGit** (`/src/`, prefix folder logic).

**Hard dependency:** the `eui` library (`ZCL_EUI_*`, `ZCX_EUI_EXCEPTION`, `ZIF_EUI_MANAGER`,
`ZFM_EUI_NEXT_SCREEN`) — NOT in this repo (github.com/bizhuka/eui). Screens, ALV popups,
JSON conversion, type creation, file up/download, logger all come from it.

## 2. Storage model (important for any feature)

* Table `ZTAQO_OPTION` (client independent): key `PACKAGE_ID` + `OPTION_ID`, header fields
  (created, description, `PREV_VALUE_CNT`, `MENU_MODE`, include `ABAP_CALLSTACK_LINE` = last caller)
  and `FIELDS` (RAWSTRING) = `CALL TRANSFORMATION id SOURCE field_opt = mt_field_value`.
* `mt_field_value` = `ZCL_AQO_HELPER=>TT_FIELD_VALUE` (hashed by `NAME`), each line:
  * `field_desc` (`ZCL_EUI_TYPE=>TS_FIELD_DESC`: name, label, ui_type, rollname, sys_type, length,
    decimals, table_kind, key, sub_fdesc, f4_table ...)
  * `is_editable` (editable in PROD)
  * `value` = `TT_HISTORY_VALUE` sorted by `CHANGED` (date!) → `{changed, login, h_value(JSON)}`.
    **Last line = current value.** One entry per day (same-day change overwrites),
    max `PREV_VALUE_CNT` entries (`ZCL_AQO_OPTION->ADD_HISTORY_VALUE`).
* JSON ↔ data: `zcl_eui_conv=>to_json( )` / `from_json( iv_mode = mc_json_mode-safe )`.
  Type of a value is rebuilt from `field_desc` via `zcl_eui_type=>create_type_descr( is_field_desc = )`.
* `ZTAQO_PREFS` – per user preferences (XML). Lock object `EZTAQO_OPTION`.

## 3. Main objects

| Object | Purpose |
|---|---|
| `ZCL_AQO_OPTION` | runtime API: `CREATE`, `FIND_BADI`, `GET_FIELD_VALUE`; protected `SAVE/DELETE/LOCK/TRANSPORT/UPDATE/ADD_HISTORY_VALUE` (editor inherits to reach them) |
| `ZCL_AQO_HELPER` | types (`TS_DB_KEY`, `TS_FIELD_VALUE`, `TS_HISTORY_VALUE`...), transport helpers, where-used (`GET_USAGE`), `IS_DEV_MANDT`, `IS_IN_EDITOR`, GOS menu |
| `ZIF_AQO_EXT` | extension hook `BEFORE_OPTION_SAVE` |
| `ZFG_AQO_MENU` | function group: search help exits `ZFM_AQO_OPTION_EXIT` (option F4 incl. value scan), `ZFM_AQO_BADI_CLASS_IMPL`, **new RFC FM `ZFM_AQO_READ_OPTION`** |
| `ZAQO_EDITOR3` | the editor report (screen 0070 + tab subscreens 0071–0076) |
| `ZAQO_CALL` | starts editor for package/option/mode |
| `src/demo/*` | `ZAQO_TESTER`, `ZCL_AQO_TESTER`, BAdI demo |

### Editor `ZAQO_EDITOR3` includes (ORDER MATTERS — definitions must precede usage)

```
cld               global types/consts, mc_pai_cmd, mc_event, lcl_editor DEFINITION, macro add_fcat_field
pref              lcl_user_prefs
tree              lcl_tree (left navigation)
076_general_info
tab               lcl_tab  – ABSTRACT base for every ALV (tab or popup)
table_alv         lcl_table_alv (edit table values)
table_comp_alv    lcl_table_comp_alv (field catalog of table)
diff              NEW lcl_diff + lcl_diff_viewer
history_logs      lcl_history_logs (CHANGED in this branch)
071_online_help
072_field_setting lcl_field_setting (tab "Field settings")
sys_compare       NEW lcl_sys_compare
073_transport     lcl_transport (tab "Transport", export/import/delete + NEW compare button)
074_usage_in_code
075_attachments   OAOR attachments
evt               INITIALIZATION / modules / FORM start_editor
editor            lcl_editor IMPLEMENTATION
```

`go_editor` (lcl_editor) holds `mo_option`, `mt_fld_value` (= field values + `cur_value TYPE REF TO data`
pointing to the live value; in PROD/non-dev it points into the dynamic screen context `mo_screen`),
`mv_read_only`, `mv_is_dev`. Key methods: `do_open`, `do_save`, `is_editable( iv_editable )`,
`sync_screen_ui( iv_message )` (call after changing values from the main screen so Save becomes enabled —
it uses `cl_gui_cfw=>set_new_ok_code`, so do NOT call it from inside a popup; set a flag and call it after the popup closes).

### lcl_tab pattern (how to add a new ALV)
* `INHERITING FROM lcl_tab FINAL FRIENDS zcl_eui_event_caller` (friends needed: handlers are protected).
* Redefine `_fill_table` (must set `mr_table`), `_get_layout`, `_get_catalog` (use macro
  `add_fcat_field 'FIELD' 'Text'` + declare `DATA lr_catalog TYPE REF TO lvc_s_fcat`), `_get_toolbar`,
  `_get_filter`, `_get_status`, `_on_hotspot_click( e_row_id e_column_id )`, `_on_user_command( sender e_ucomm )`.
* `show( )` = popup ALV; `pbo( )` = ALV in a tab container `CUST_07x`.
* Base `_on_toolbar` clears the standard ALV toolbar → only your `_get_toolbar` buttons appear.
* Row color: `rs_layout-info_fname = 'ROW_COLOR'` (char4 `Cxyz`).

## 4. Conventions (follow them)

* **ABAP 7.02 compatible syntax**: no inline declarations, no `NEW`/`VALUE`/`COND`/string templates,
  no expressions in `DO n TIMES`, `INDEX`, `CASE`, `CONCATENATE` operands → precompute into variables.
  `lines( )` in IF/CHECK is fine. Classic `CREATE OBJECT`, `FIELD-SYMBOLS`, `REFERENCE INTO`.
* Naming: `lv_/ls_/lt_/lr_/lo_`, `mv_/mt_/mo_` attributes, `iv_/is_/it_/ir_/io_`, `rv_/rt_`, `cv_`,
  constants `mc_`, local classes `lcl_`. Private helper methods start with `_`.
* ASCII only in `.abap` files (no `№` etc.). abapGit XML files keep UTF-8 BOM.
* **Text symbols**: write `'English text'(abc)`; the textpool lives in `src/zaqo_editor3.prog.xml`
  (`<TPOOL>` English + `<I18N_TPOOL>` language `R` Russian) — add BOTH, items sorted by KEY,
  `LENGTH` ≥ longest translation. Check that a key is unused first:
  `grep -o "<KEY>[^<]*" src/zaqo_editor3.prog.xml`. Key ranges used by this branch: `C01–C25`, `D01–D06`, `H01–H09`.
* New include = `zaqo_editor3_<name>.prog.abap` + `.prog.xml` (`SUBC I`, copy an existing include xml) + `INCLUDE` line in `zaqo_editor3.prog.abap`.
* New FM in `ZFG_AQO_MENU`: `zfg_aqo_menu.fugr.<fm>.abap` + `<item>` in `zfg_aqo_menu.fugr.xml`
  (`<REMOTE_CALL>R</REMOTE_CALL>` for RFC, parameters by value = no `<REFERENCE>`).
* Messages: class `ZAQO_MESSAGE` or literal text symbols with `MESSAGE ... TYPE 'S' DISPLAY LIKE 'E'`.
* Commit messages: imperative summary + bullet list; no model names.

## 5. Features implemented in branch `claude/blissful-euler-i8a9gr` (commit 45ac5b5)

Status (2026-11-29): **active on R1S-200** (packages `$AQO`/`$EUI`, no TR). 45ac5b5 was already active there;
c4a9ecb (cell diff) was deployed via ABAP FS and activated, text symbol D06 added in EN only (RU missing on R1S).
A temporary ABAP Unit test of `lcl_diff=>compare_values` (table/range/memo/scalar) passed on R1S, then was removed.
GUI behaviour (popups, colours, filter) NOT yet tested by the user.

### 5.1 Generic diff (cell level) — `zaqo_editor3_diff.prog.abap`
* Public API unchanged for callers: `lcl_diff=>show( ir_old ir_new iv_title iv_old_title iv_new_title )`,
  `lcl_diff=>json_to_data( iv_json is_field_desc )`, `lcl_diff=>compare( stringtab, stringtab )` (LCS).
* `lcl_diff=>compare_values( ir_old ir_new )` → `ts_result` {`table` (REF TO dynamic table),
  `t_column`, `t_cell` (cells to highlight), counters}. Steps:
  1. `_get_columns` from the NEW value type (both sides have the same type): table of structures →
     1 column per component (includes flattened via `get_components( )`/`as_include`); elementary
     line / elementary value / memo string → 1 column `VALUE`. Deep components (table/struct/ref)
     become STRING columns with JSON. Label = DDIC `scrtext_m` (via `get_ddic_field`) else name.
  2. `_get_rows`: 1 row per table line (memo string → 1 row per text line); row text = cells joined `' | '`.
  3. Rows matched by `compare( )` on row texts: trim common prefix/suffix, LCS DP matrix
     (`int4_table`, limit `mc_max_matrix = 1 000 000`, else all deleted + all inserted), consecutive
     delete/insert runs paired positionally into "changed" rows.
  4. `_create_result_table` (RTTC): `_STATUS`(c1, tech) `_OLD_LINE`(i) `<comp>_O`... `_ICON`(ICON_D,
     separator column with status icon) `_NEW_LINE`(i) `<comp>_N`... (original component types →
     dates/amounts formatted; names > 28 chars → `C<nnn>_O/_N`).
  5. Cells to highlight (`t_cell`, sorted row/style/column): changed row → only cells where
     `<x>_O <> <x>_N`, both sides `alv_style_color_total + font_bold` (yellow); inserted row → all `_N`
     cells `alv_style_color_positive` (green); deleted row → all `_O` cells `alv_style_color_negative` (red).
     Constants from `INCLUDE <cl_alv_control>` inside `compare_values`.
* `lcl_diff_viewer` (popup, lcl_tab): redefines `_create_alv` to `SET HANDLER _on_change_styles FOR mo_alv`.
  Event `ZCL_EUI_ALV=>CHANGE_STYLES` is raised from the grid's `on_before_send` (style table `mt_data`
  is ready). Handler creates `ZCL_EUI_ALV_STYLE( io_grid )` and calls `set_style( it_rows = 1 row
  with style, it_columns = its columns )` once per (row, style). Reference usage: eui demo
  `ZEUI_TEST_ALV_STYLES`. Grid title = "old title <-> new title: n changed, n inserted, n deleted";
  column tooltips = old/new title; toolbar check-button "Only differences" = ALV filter `_STATUS <> '='`.
* History (`5.2`) and system compare (`5.3`) call only `lcl_diff=>show`, so they get the cell diff automatically.

### 5.2 History compare & rollback — `zaqo_editor3_history_logs.prog.abap`
* Opened from tab Field settings → column "View logs" (only when field has >1 history entries).
* Rows are newest first; `sel_mode = 'A'`. Selection = selected rows, else current cell.
* Button **Compare** (`_COMPARE`): 2 rows → older (higher index) left vs newer right;
  1 row → that version vs current editor value (`mr_fld_value->cur_value`).
* Button **Restore version** (`_RESTORE`): exactly 1 row, field must be editable
  (`go_editor->is_editable( is_editable )`), confirm popup, then `<cur_value> = <_VALUE>`, sets
  public `mv_restored`. `lcl_field_setting->_on_hotspot_click` calls `sync_screen_ui` after the popup
  closes when `mv_restored = abap_true`. Nothing is written to DB until the user presses Save
  (save adds a new history entry).
* `mr_fld_copy` (copy with `is_editable = abap_undefined`) is still used for read-only display;
  `mr_fld_value` is the original field used for restore.

### 5.3 Compare with other system — `zaqo_editor3_sys_compare.prog.abap` + RFC FM
* Tab Transport → button **Compare with system** (`_SYS_COMPARE`) → `lcl_sys_compare=>start( ms_db_key )`.
* Popup asks RFC destination (`RFCDES-RFCDEST`, remembered in class-data for the session).
* Calls `ZFM_AQO_READ_OPTION DESTINATION lv_dest` (IV_PACKAGE_ID, IV_OPTION_ID → EV_FIELDS xstring,
  EV_DESCRIPTION, EV_SYSID, EV_MANDT; exceptions NOT_FOUND, NO_AUTHORITY + system/communication failure).
  Why custom FM: `RFC_READ_TABLE` / `RFC_GET_TABLE_ENTRIES` cannot return RAWSTRING `FIELDS`.
  FM checks `VIEW_AUTHORITY_CHECK` action 'S' on `ZTAQO_OPTION` (S_TABU_DIS/S_TABU_NAM) — may be
  too strict for PRD users; user may decide to remove it.
* Remote XML → `tt_field_value`; per field the last history JSON is converted into the LOCAL
  declaration (local `field_desc` has priority) and compared with the editor's current value
  (`cur_value`, includes unsaved changes) using ABAP data comparison.
* Status (also sort order): `1` values differ (red), `2` error (red), `3` equal values but declaration
  differs (yellow; compares ui_type/sys_type/length/decimals/sub_fdesc), `4` only in current system,
  `5` only in remote system (grey), `9` equal (green). Default filter hides equal rows
  ("Only differences" toggle); title shows "No differences" when all equal.
* Columns: name, label, kind, result, compare icon (hotspot → `lcl_diff=>show`, remote left / current right),
  changed/user current, changed/user remote.
* Button **Take remote value**: for selected rows with status "differ", existing on both sides and
  editable → `<local> = <remote>`; sets `mv_copied`; transport tab then calls `sync_screen_ui`
  (user must Save). Disabled when editor is read-only.
* Test locally with destination `NONE` (all fields must be "Equal"; change something unsaved → "Values differ").

### 5.3a Changes of 2026-11-29 (active on R1S-200, not committed yet at time of writing)
* `lcl_tab->_on_toolbar` rebuilds the toolbar also when `e_interactive = 'X'` (before: `set_toolbar_interactive( )`
  emptied the toolbar). New `lcl_tab->_add_toggle_button` ('Text: ON/OFF', icon filter/filter_undo) used by
  diff viewer and sys compare.
* Diff "Only differences" ON = rows `_STATUS <> '='` AND columns hidden (`no_out` via frontend fcat) when
  `ts_column-is_diff = false` and not `is_key` (user defined table key) and > 1 column. State remembered in
  class-data `mv_last_only_diff` for the next popups of the session.
* `_ICON` column: changed row = `ICON_COMPARE`, hotspot -> `lcl_diff=>drill_down( )`:
  row details (`compare_row`: 1 row per column FIELD|VALUE, typed cells kept in `ts_result-t_pair`) ->
  click again -> `compare_values( iv_words = 'X' )` of the cell (nested table restored from JSON via
  `ts_column-deep_type`; 1-line text split into words; simple value -> 1 row). 1-column results drill
  directly into the cell; simple values stop with message D09.
* `compare_values( is_field_desc )` / `show( is_field_desc )`: column labels from the AQO declaration
  (`sub_fdesc`) instead of DDIC labels.
* History popup: button **Compare with system** after **Compare** -> `lcl_sys_compare=>compare_field( )`
  (remote value of this field <-> current value). Include `sys_compare` moved before `history_logs`.
  `lcl_sys_compare` split: `_read_remote` (RFC popup + call), `_get_last_history`, `_show_diff`.
* `ZFM_AQO_READ_OPTION`: `VIEW_AUTHORITY_CHECK` commented out (only S_RFC needed).
* Text symbols D07-D09, H10, TG1, TG2 (EN+RU in XML; on R1S only EN).
* Real test data: R1S option `ZPY_047` / `REPORT`, field `T_F200_OPT` (sorted table key TRAN_KIND+FLD,
  nested range LGART, 5 versions).

### 5.3b Changes of 2026-11-30 (after first GUI test; active on R1S-200, not committed)
* "Only differences" hides equal key columns too (`is_key` removed).
* Grid title (LVC_TITLE = 70 chars, was truncated) = `<what>: <old> <-> <new>`; `<what>` = field name
  (`show( )` passes `is_field_desc-name`), drill down appends ` / #row / column`; too long -> last part only.
  Counts moved to toolbar (disabled buttons, only non-zero; D03/D04 without comma).
* Drill down stops earlier (`lcl_diff=>_get_drill`, public `can_drill`): only tables/structures
  (even 1 side empty) and texts filled on both sides with several words. Row with 1 changed cell -> its
  values directly; several changed cells with at least 1 complex -> row details. Not drillable icons get
  `cl_gui_alv_grid=>mc_style_hotspot_no` in new `_STYLE` (LVC_T_STYL) component, `layout-stylefname`.
* Row details text applies conversion exits for C fields with edit mask (SPRAS shown as `EN`).
* Cell values in popup (reuse): `_edit_1_value` of Field settings moved to public `lcl_editor->show_value( )`
  (range -> `show_range`, table -> `lcl_table_alv`, string -> `zcl_eui_memo`, other -> `edit_in_popup`;
  read only if `is_editable = abap_undefined`). Used by Field settings, History popup (`_VALUE_UI`) and diff
  viewer. Diff: `ts_column-is_popup` (nested table/range or string component), `ts_column-fld_desc` /
  `ts_pair-fld_desc` from declaration (fallback `zcl_eui_type=>get_field_desc( )` by data);
  `lcl_diff=>can_show_cell( )` / `get_cell_value( )`; old/new value columns are hotspots, empty cells get
  `mc_style_hotspot_no`.
* Row matching, 2 passes: LCS on whole row text, then inside each delete/insert block LCS on key text
  (`ts_column-is_key` = user defined table key, else all non-deep columns; skipped if key = all columns).
  Same key -> changed row; leftovers paired side by side (`_pair_lines`). `_get_lcs_ops` has separate
  old/new ranges. Real case: STRUCT_OPT-ALT_LAND_TEXT R1D vs R1S (EMAILS differ in most rows) was fully
  shifted before; now 90 inserted at top, AD<->AD ... (210 changed, 19 inserted).
* History: Compare needs exactly 2 versions (H02/H04 changed; H05 unused).
* System compare list: values differ = yellow (C300, led yellow); declaration-only difference = no color
  (led green); error stays red.

### 5.4 Other changes
* `zaqo_editor3.prog.abap` – 2 new INCLUDEs; `zaqo_editor3.prog.xml` – 39 new text symbols (EN+RU).
* `README.md` – section "Compare & rollback".

### 5.5 Things to verify on first activation (risk list)
1. Icons `ICON_COMPARE`, `ICON_SYSTEM_UNDO` exist on the release (else replace).
2. `cntb_btype_check` + `checked` toggle button renders; `set_toolbar_interactive( )` refreshes it.
3. `zcl_eui_screen=>edit_in_popup` works with `RFCDES-RFCDEST` (F4 for destination).
4. Diff popup: R1S eui HAS `ZCL_EUI_ALV_STYLE` + event `CHANGE_STYLES` (raised in `on_before_send`) and RTTC
   accepts `_STATUS` etc. (unit test). Still open (GUI): highlighted cells correct after "Only differences" filter.
   Evidence: `LVC_S_DATA-ROW_POS` = output line, `ROW_ID` = outtab index (eui `_merge` reads data table INDEX row_id).
   Cosmetic: value columns have no `no_zero` -> empty side of inserted/deleted row shows `0` for numbers.
5. Restore in DEV (no `mo_screen`) and in PROD (cur_value points to screen context) – Save button must become active.
6. Assigning history `_VALUE` (dynamic structure component) to `cur_value` for table/range fields (types are built from the same field_desc → should be compatible).
7. RFC FM activation as remote-enabled; behaviour when the target system has no AQO (system_failure message is shown).

## 6. Search across options (already exists — checked, not changed)
Search help `ZHAQO_OPTION` with exit `ZFM_AQO_OPTION_EXIT`: field `SCAN_ALL_VALUE` does
`xstring_to_string( fields ) NS value` → plain substring, case-insensitive, **no wildcards**
(`4711*` searches a literal `*`). Field names are inside the XML, so a field name search works as a
rough where-used. Possible improvement offered to the user (not done): support `*`/`+` patterns via `CP`.

## 7. Backlog (ideas from the planning session, not started; user chose only 5.2/5.3 so far)
* Quality: ABAP Unit tests for `ZCL_AQO_OPTION`/`ZCL_AQO_HELPER`, `abaplint.json` + GitHub Actions
  (note: `abaplint.json` is already in `.abapgit.xml` IGNORE list), eui dependency check.
* Runtime: lightweight read-only `read( )`, per-session cache, typed getters (`get_range`, `check_in_range`),
  more `ZIF_AQO_EXT` hooks (after save, validate field, on read), validity periods.
* Editor: copy/rename option, bulk export/import of a package, Excel up/download of table fields,
  field validation rules (mandatory/regex/min/max), change reason/ticket on save, wildcard value search.
* Governance: auth object `ZAQO`, four-eyes approval in PROD, change notifications, audit report.
* Modernization: OData/RAP + Fiori, ABAP Cloud study, REST read endpoint.

## 8. Tooling notes
* User's real system: ABAP FS (VS Code) connection `r1s-200`, skill `C:\Users\modek\.agents\skills\abap-fs`
  on the user's Windows PC. Only reachable from a session running on that PC (Claude Desktop / local
  Claude Code / `claude remote-control` in that folder) — a cloud session cannot use it.
* eui source for reference (read only): `git clone --depth 1 https://github.com/bizhuka/eui`.
* No SAP system in the cloud container — code cannot be executed here; user tests in SAP via abapGit pull.
* Offline syntax/parser check (expect noise for missing eui lib, type pools and macros in includes):
  ```bash
  npm i @abaplint/cli          # in a scratch dir
  # abaplint.json: {"global":{"files":"/src/**/*.*"},"syntax":{"version":"v702","errorNamespace":"^(Z|Y|LCL_)"},
  #                 "rules":{"parser_error":true,"check_syntax":true}}
  npx abaplint abaplint.json | grep parser_error | grep -v add_fcat_field
  ```
  Don't commit the temporary `abaplint.json` unless asked.
* Development branch: `claude/blissful-euler-i8a9gr` (based on master 7b66b35).
