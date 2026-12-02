*&---------------------------------------------------------------------*
*& Side by side comparison of 2 values (history versions, other systems)
*& Result is a dynamic table: _OLD_LINE <comp>_O ... _ICON _NEW_LINE <comp>_N ...
*& Different cells are highlighted via ZCL_EUI_ALV_STYLE
*&---------------------------------------------------------------------*

CLASS lcl_diff DEFINITION FINAL.
  PUBLIC SECTION.
    CONSTANTS:
      BEGIN OF mc_status,
        equal  TYPE char1 VALUE '=',
        insert TYPE char1 VALUE '+',
        delete TYPE char1 VALUE '-',
        change TYPE char1 VALUE '~',
      END OF mc_status,

      BEGIN OF mc_field,
        status   TYPE lvc_fname VALUE '_STATUS',
        icon     TYPE lvc_fname VALUE '_ICON',
        old_line TYPE lvc_fname VALUE '_OLD_LINE',
        new_line TYPE lvc_fname VALUE '_NEW_LINE',
        style    TYPE lvc_fname VALUE '_STYLE', " Not clickable icons
      END OF mc_field.

    TYPES:
      " Result of LCS
      BEGIN OF ts_line,
        status   TYPE char1,
        old_line TYPE i,
        new_line TYPE i,
      END OF ts_line,
      tt_line TYPE STANDARD TABLE OF ts_line WITH DEFAULT KEY,

      " 1 column of value = 2 columns in result (old & new)
      BEGIN OF ts_column,
        name      TYPE string,    " Component name. Empty = whole row (elementary)
        label     TYPE string,
        old_fld   TYPE lvc_fname,
        new_fld   TYPE lvc_fname,
        type      TYPE REF TO cl_abap_datadescr,
        is_deep   TYPE abap_bool, " Shown as JSON
        deep_type TYPE REF TO cl_abap_datadescr, " Original type of JSON column
        is_diff   TYPE abap_bool, " Old <> new at least in 1 row
        is_key    TYPE abap_bool, " Rows with the same key are changed (not deleted & inserted)
        is_popup  TYPE abap_bool, " Cell value can be shown in popup (table, range, memo text)
        fld_desc  TYPE zcl_eui_type=>ts_field_desc, " From option declaration
      END OF ts_column,
      tt_column TYPE STANDARD TABLE OF ts_column WITH DEFAULT KEY,

      " Old & new cell values (for row details. Index = row of result table)
      BEGIN OF ts_pair,
        old      TYPE REF TO data,
        new      TYPE REF TO data,
        fld_desc TYPE zcl_eui_type=>ts_field_desc, " Of source column
      END OF ts_pair,
      tt_pair TYPE STANDARD TABLE OF ts_pair WITH DEFAULT KEY,

      " Highlighted cell
      BEGIN OF ts_cell,
        row    TYPE i,
        style  TYPE zcl_eui_alv_style=>x4,
        column TYPE lvc_fname,
      END OF ts_cell,
      tt_cell TYPE SORTED TABLE OF ts_cell WITH UNIQUE KEY row style column,

      BEGIN OF ts_result,
        table    TYPE REF TO data,
        t_column TYPE tt_column,
        t_cell   TYPE tt_cell,
        t_pair   TYPE tt_pair, " Only for row details
        changed  TYPE i,
        inserted TYPE i,
        deleted  TYPE i,
      END OF ts_result.

    CLASS-METHODS:
      " Line based diff (LCS). Lines are equal if whole texts are equal
      " it_old_key & it_new_key -> 2nd pass for not equal lines: the same key = changed line
      compare
        IMPORTING it_old         TYPE stringtab
                  it_new         TYPE stringtab
                  it_old_key     TYPE stringtab OPTIONAL
                  it_new_key     TYPE stringtab OPTIONAL
        RETURNING VALUE(rt_line) TYPE tt_line,

      " Cell based diff of 2 values with the same type
      " iv_words = abap_true -> 1 line text is split into words
      " is_field_desc -> column labels from option declaration
      compare_values
        IMPORTING ir_old           TYPE REF TO data
                  ir_new           TYPE REF TO data
                  iv_words         TYPE abap_bool DEFAULT abap_false
                  is_field_desc    TYPE zcl_eui_type=>ts_field_desc OPTIONAL
        RETURNING VALUE(rs_result) TYPE ts_result
        RAISING   zcx_eui_exception,

      " 1 row of result -> 1 row per column (field | value)
      compare_row
        IMPORTING is_result        TYPE ts_result
                  iv_row           TYPE i
        RETURNING VALUE(rs_result) TYPE ts_result
        RAISING   zcx_eui_exception,

      " Next level of 1 row of result (Initial table -> nothing more to show)
      "  1 changed cell (or 1 row of row details) -> compare its values
      "  several changed cells                    -> row details
      " Only tables & texts with several words. Simple values are already visible
      drill_down
        IMPORTING is_result TYPE ts_result
                  iv_row    TYPE i
        EXPORTING es_result TYPE ts_result
                  ev_label  TYPE string
        RAISING   zcx_eui_exception,

      " drill_down( ) would show something
      can_drill
        IMPORTING is_result     TYPE ts_result
                  iv_row        TYPE i
        RETURNING VALUE(rv_yes) TYPE abap_bool
        RAISING   zcx_eui_exception,

      " Typed cell value (Initial if the side is empty)
      get_cell
        IMPORTING is_result      TYPE ts_result
                  iv_row         TYPE i
                  is_column      TYPE ts_column
                  iv_old         TYPE abap_bool
        RETURNING VALUE(rr_cell) TYPE REF TO data
        RAISING   zcx_eui_exception,

      " Cell has a table, range or memo text (-> lcl_editor->show_value( ))
      can_show_cell
        IMPORTING is_result     TYPE ts_result
                  iv_row        TYPE i
                  is_column     TYPE ts_column
                  iv_old        TYPE abap_bool
        RETURNING VALUE(rv_yes) TYPE abap_bool,

      " Typed cell value with its description (Row details -> value of the field)
      get_cell_value
        IMPORTING is_result   TYPE ts_result
                  iv_row      TYPE i
                  is_column   TYPE ts_column
                  iv_old      TYPE abap_bool
        EXPORTING er_value    TYPE REF TO data
                  es_fld_desc TYPE zcl_eui_type=>ts_field_desc
        RAISING   zcx_eui_exception,

      " compare_values( ) + popup
      show
        IMPORTING ir_old        TYPE REF TO data
                  ir_new        TYPE REF TO data
                  iv_title      TYPE csequence
                  iv_old_title  TYPE csequence
                  iv_new_title  TYPE csequence
                  is_field_desc TYPE zcl_eui_type=>ts_field_desc OPTIONAL,

      " Popup with result
      " iv_what -> what is compared (field name / row / column)
      show_result
        IMPORTING is_result    TYPE ts_result
                  iv_title     TYPE csequence
                  iv_what      TYPE csequence OPTIONAL
                  iv_old_title TYPE csequence
                  iv_new_title TYPE csequence,

      " Stored value -> data (type is based on field description)
      json_to_data
        IMPORTING iv_json        TYPE string
                  is_field_desc  TYPE zcl_eui_type=>ts_field_desc
        RETURNING VALUE(rr_data) TYPE REF TO data
        RAISING   zcx_eui_exception.

  PRIVATE SECTION.
    TYPES:
      BEGIN OF ts_row,
        text TYPE string,        " For LCS
        key  TYPE string,        " Text of key columns (2-nd pass of LCS)
        ref  TYPE REF TO data,   " Row of table (or the value itself)
      END OF ts_row,
      tt_row TYPE STANDARD TABLE OF ts_row WITH DEFAULT KEY,

      " Row details: 1 row per column
      BEGIN OF ts_field,
        field TYPE string,
        value TYPE string,
      END OF ts_field,
      tt_field TYPE STANDARD TABLE OF ts_field WITH NON-UNIQUE KEY field.

    CONSTANTS:
      " Max size of LCS matrix. Otherwise compare line by line
      mc_max_matrix TYPE i VALUE 1000000,
      mc_separator  TYPE string VALUE ` | `,

      BEGIN OF mc_drill,
        none   TYPE char1 VALUE '',
        values TYPE char1 VALUE 'V', " Compare values of 1 cell
        row    TYPE char1 VALUE 'R', " Row details
      END OF mc_drill.

    CLASS-METHODS:
      " What drill_down( ) does. er_old & er_new only if requested
      _get_drill
        IMPORTING is_result TYPE ts_result
                  iv_row    TYPE i
        EXPORTING ev_mode   TYPE char1
                  er_old    TYPE REF TO data
                  er_new    TYPE REF TO data
                  ev_label  TYPE string
        RAISING   zcx_eui_exception,

      _get_columns
        IMPORTING ir_value         TYPE REF TO data
                  iv_words         TYPE abap_bool
        RETURNING VALUE(rt_column) TYPE tt_column,

      " Declaration of option: labels (priority over DDIC labels) & UI types of cells
      _set_labels
        IMPORTING is_field_desc TYPE zcl_eui_type=>ts_field_desc
        CHANGING  ct_column     TYPE tt_column,

      " Old & new values of 1 cell can be compared deeper:
      "  table or structure (even if 1 side is empty)
      "  both texts are filled and have several words/lines
      _can_split
        IMPORTING ir_old        TYPE REF TO data
                  ir_new        TYPE REF TO data
        RETURNING VALUE(rv_yes) TYPE abap_bool,

      _add_column
        IMPORTING iv_name   TYPE csequence
                  iv_value  TYPE any
        CHANGING  ct_column TYPE tt_column,

      _get_comp_names
        IMPORTING io_struc       TYPE REF TO cl_abap_structdescr
        RETURNING VALUE(rt_name) TYPE stringtab,

      _get_rows
        IMPORTING ir_value      TYPE REF TO data
                  it_column     TYPE tt_column
                  iv_words      TYPE abap_bool
        EXPORTING et_row        TYPE tt_row
        CHANGING  ct_text_lines TYPE stringtab,

      _get_cell
        IMPORTING ir_row         TYPE REF TO data
                  is_column      TYPE ts_column
        RETURNING VALUE(rr_cell) TYPE REF TO data,

      _value_to_text
        IMPORTING iv_value       TYPE any
        RETURNING VALUE(rv_text) TYPE string,

      _create_result_table
        IMPORTING it_column       TYPE tt_column
        RETURNING VALUE(rr_table) TYPE REF TO data
        RAISING   zcx_eui_exception,

      _copy_cells
        IMPORTING ir_row    TYPE REF TO data
                  it_column TYPE tt_column
                  iv_old    TYPE abap_bool
        CHANGING  cs_out    TYPE any,

      _get_lcs_ops
        IMPORTING it_old      TYPE stringtab
                  it_new      TYPE stringtab
                  iv_old_from TYPE i
                  iv_old_to   TYPE i
                  iv_new_from TYPE i
                  iv_new_to   TYPE i
        CHANGING  ct_op       TYPE tt_line,

      " Block of deleted & inserted lines -> match by key (if passed), the rest side by side
      _flush
        IMPORTING it_old_key TYPE stringtab
                  it_new_key TYPE stringtab
        CHANGING  ct_del     TYPE int4_table
                  ct_ins     TYPE int4_table
                  ct_line    TYPE tt_line,

      " Deleted & inserted lines side by side as changed
      _pair_lines
        CHANGING ct_del  TYPE int4_table
                 ct_ins  TYPE int4_table
                 ct_line TYPE tt_line,

      _add_line
        IMPORTING iv_status TYPE char1
                  iv_old    TYPE i
                  iv_new    TYPE i
        CHANGING  ct_line   TYPE tt_line.
ENDCLASS.

*&---------------------------------------------------------------------*
*&---------------------------------------------------------------------*

CLASS lcl_diff_viewer DEFINITION INHERITING FROM lcl_tab FINAL FRIENDS zcl_eui_event_caller.
  PUBLIC SECTION.
    METHODS:
      constructor
        IMPORTING is_result    TYPE lcl_diff=>ts_result
                  iv_title     TYPE csequence
                  iv_what      TYPE csequence OPTIONAL
                  iv_old_title TYPE csequence
                  iv_new_title TYPE csequence.

  PROTECTED SECTION.
    METHODS:
      _fill_table       REDEFINITION,
      _create_alv       REDEFINITION,
      _get_layout       REDEFINITION,
      _get_catalog      REDEFINITION,
      _get_filter       REDEFINITION,
      _get_status       REDEFINITION,
      _get_toolbar      REDEFINITION,
      _on_hotspot_click REDEFINITION,
      _on_user_command  REDEFINITION.

  PRIVATE SECTION.
    CONSTANTS:
      BEGIN OF mc_button,
        only_diff TYPE syucomm VALUE '_ONLY_DIFF',
      END OF mc_button.

    CLASS-DATA:
      " Last state of 'Only differences' in current session (for next popups)
      mv_last_only_diff TYPE abap_bool.

    DATA:
      ms_result    TYPE lcl_diff=>ts_result,
      mv_title     TYPE string,
      mv_what      TYPE string, " Path: field / row / column
      mv_old_title TYPE string,
      mv_new_title TYPE string,
      mv_only_diff TYPE abap_bool,
      mt_hidden    TYPE lvc_t_fnam. " Columns hidden by 'Only differences' (not by the user)

    METHODS:
      _on_change_styles FOR EVENT change_styles OF zcl_eui_alv
        IMPORTING
          sender,

      " Icon is clickable only if there is something more to compare
      " Cell is clickable only if it has a table, range or memo text
      _set_hotspots,

      " Popup with value of 1 cell (the same as in 'Field settings' tab)
      _show_cell
        IMPORTING iv_row    TYPE i
                  is_column TYPE lcl_diff=>ts_column
                  iv_old    TYPE abap_bool,

      " 'N changed' info button
      _add_count
        IMPORTING iv_icon    TYPE icon_d
                  iv_count   TYPE i
                  iv_text    TYPE csequence
        CHANGING  ct_toolbar TYPE ttb_button,

      " 'Only differences' hides columns where old & new values are the same
      _is_hidden
        IMPORTING is_column     TYPE lcl_diff=>ts_column
        RETURNING VALUE(rv_yes) TYPE abap_bool,

      _apply_only_diff
        IMPORTING io_grid TYPE REF TO cl_gui_alv_grid.
ENDCLASS.

*&---------------------------------------------------------------------*
*&---------------------------------------------------------------------*

CLASS lcl_diff IMPLEMENTATION.
  METHOD compare_values.
    INCLUDE <cl_alv_control>.

    DATA lt_old_text  TYPE stringtab.
    DATA lt_new_text  TYPE stringtab.
    DATA lt_old_row   TYPE tt_row.
    DATA lt_new_row   TYPE tt_row.
    DATA lt_old_key   TYPE stringtab.
    DATA lt_new_key   TYPE stringtab.
    DATA lt_old_match TYPE stringtab.
    DATA lt_new_match TYPE stringtab.
    DATA lt_line      TYPE tt_line.
    DATA ls_line      TYPE ts_line.
    DATA ls_row       TYPE ts_row.
    DATA ls_cell      TYPE ts_cell.
    DATA lv_index     TYPE i.
    DATA lv_changed   TYPE abap_bool.
    DATA lv_style_chg TYPE zcl_eui_alv_style=>x4.
    DATA lv_style_ins TYPE zcl_eui_alv_style=>x4.
    DATA lv_style_del TYPE zcl_eui_alv_style=>x4.
    FIELD-SYMBOLS: <lt_out>    TYPE STANDARD TABLE,
                   <ls_out>    TYPE any,
                   <ls_column> TYPE ts_column,
                   <lv_dest>   TYPE any,
                   <lv_old>    TYPE any,
                   <lv_new>    TYPE any.

    lv_style_chg = alv_style_color_total BIT-OR alv_style_font_bold.
    lv_style_ins = alv_style_color_positive.
    lv_style_del = alv_style_color_negative.

    " Both values have the same type. Prefer the new one
    IF ir_new IS NOT INITIAL.
      rs_result-t_column = _get_columns( ir_value = ir_new
                                         iv_words = iv_words ).
    ELSE.
      rs_result-t_column = _get_columns( ir_value = ir_old
                                         iv_words = iv_words ).
    ENDIF.
    _set_labels( EXPORTING is_field_desc = is_field_desc
                 CHANGING  ct_column     = rs_result-t_column ).

    _get_rows( EXPORTING ir_value      = ir_old
                         it_column     = rs_result-t_column
                         iv_words      = iv_words
               IMPORTING et_row        = lt_old_row
               CHANGING  ct_text_lines = lt_old_text ).
    _get_rows( EXPORTING ir_value      = ir_new
                         it_column     = rs_result-t_column
                         iv_words      = iv_words
               IMPORTING et_row        = lt_new_row
               CHANGING  ct_text_lines = lt_new_text ).

    " Match rows by whole text, then by key (the same key -> changed row)
    LOOP AT lt_old_row INTO ls_row.
      APPEND ls_row-text TO lt_old_key.
      APPEND ls_row-key  TO lt_old_match.
    ENDLOOP.
    LOOP AT lt_new_row INTO ls_row.
      APPEND ls_row-text TO lt_new_key.
      APPEND ls_row-key  TO lt_new_match.
    ENDLOOP.

    " Key = whole row -> no sense in 2-nd pass
    READ TABLE rs_result-t_column TRANSPORTING NO FIELDS WITH KEY is_key = abap_false.
    IF sy-subrc <> 0.
      CLEAR: lt_old_match,
             lt_new_match.
    ENDIF.

    lt_line = compare( it_old     = lt_old_key
                       it_new     = lt_new_key
                       it_old_key = lt_old_match
                       it_new_key = lt_new_match ).

    rs_result-table = _create_result_table( rs_result-t_column ).
    ASSIGN rs_result-table->* TO <lt_out>.

    LOOP AT lt_line INTO ls_line.
      APPEND INITIAL LINE TO <lt_out> ASSIGNING <ls_out>.
      lv_index = sy-tabix.

      ASSIGN COMPONENT mc_field-status OF STRUCTURE <ls_out> TO <lv_dest>.
      <lv_dest> = ls_line-status.

      ASSIGN COMPONENT mc_field-icon OF STRUCTURE <ls_out> TO <lv_dest>.
      CASE ls_line-status.
        WHEN mc_status-change.
          " Click -> compare cell values
          <lv_dest> = icon_compare.
          rs_result-changed = rs_result-changed + 1.
        WHEN mc_status-insert.
          <lv_dest> = icon_insert_row.
          rs_result-inserted = rs_result-inserted + 1.
        WHEN mc_status-delete.
          <lv_dest> = icon_delete_row.
          rs_result-deleted = rs_result-deleted + 1.
      ENDCASE.

      " Old part
      IF ls_line-old_line > 0.
        ASSIGN COMPONENT mc_field-old_line OF STRUCTURE <ls_out> TO <lv_dest>.
        <lv_dest> = ls_line-old_line.

        READ TABLE lt_old_row INTO ls_row INDEX ls_line-old_line.
        _copy_cells( EXPORTING ir_row    = ls_row-ref
                               it_column = rs_result-t_column
                               iv_old    = abap_true
                     CHANGING  cs_out    = <ls_out> ).
      ENDIF.

      " New part
      IF ls_line-new_line > 0.
        ASSIGN COMPONENT mc_field-new_line OF STRUCTURE <ls_out> TO <lv_dest>.
        <lv_dest> = ls_line-new_line.

        READ TABLE lt_new_row INTO ls_row INDEX ls_line-new_line.
        _copy_cells( EXPORTING ir_row    = ls_row-ref
                               it_column = rs_result-t_column
                               iv_old    = abap_false
                     CHANGING  cs_out    = <ls_out> ).
      ENDIF.

      CHECK ls_line-status <> mc_status-equal.

      " Which cells to highlight
      LOOP AT rs_result-t_column ASSIGNING <ls_column>.
        CLEAR ls_cell.
        ls_cell-row = lv_index.

        " Old & new values of the column differ (empty side is initial)
        ASSIGN COMPONENT <ls_column>-old_fld OF STRUCTURE <ls_out> TO <lv_old>.
        ASSIGN COMPONENT <ls_column>-new_fld OF STRUCTURE <ls_out> TO <lv_new>.
        lv_changed = abap_false.
        IF <lv_old> <> <lv_new>.
          lv_changed = abap_true.
          <ls_column>-is_diff = abap_true.
        ENDIF.

        CASE ls_line-status.
          WHEN mc_status-insert.
            ls_cell-column = <ls_column>-new_fld.
            ls_cell-style  = lv_style_ins.
            INSERT ls_cell INTO TABLE rs_result-t_cell.

          WHEN mc_status-delete.
            ls_cell-column = <ls_column>-old_fld.
            ls_cell-style  = lv_style_del.
            INSERT ls_cell INTO TABLE rs_result-t_cell.

          WHEN mc_status-change.
            CHECK lv_changed = abap_true.

            ls_cell-style  = lv_style_chg.
            ls_cell-column = <ls_column>-old_fld.
            INSERT ls_cell INTO TABLE rs_result-t_cell.
            ls_cell-column = <ls_column>-new_fld.
            INSERT ls_cell INTO TABLE rs_result-t_cell.
        ENDCASE.
      ENDLOOP.
    ENDLOOP.
  ENDMETHOD.

  METHOD compare_row.
    TYPES tt_ref  TYPE STANDARD TABLE OF REF TO data WITH DEFAULT KEY.
    TYPES tt_desc TYPE STANDARD TABLE OF zcl_eui_type=>ts_field_desc WITH DEFAULT KEY.
    DATA lt_old_ref  TYPE tt_ref.
    DATA lt_new_ref  TYPE tt_ref.
    DATA lt_old_desc TYPE tt_desc.
    DATA lt_new_desc TYPE tt_desc.
    DATA ls_desc     TYPE zcl_eui_type=>ts_field_desc.
    DATA lr_cell    TYPE REF TO data.
    DATA ls_pair    TYPE ts_pair.
    DATA lt_old     TYPE tt_field.
    DATA lt_new     TYPE tt_field.
    DATA ls_field   TYPE ts_field.
    DATA lr_old     TYPE REF TO data.
    DATA lr_new     TYPE REF TO data.
    DATA lv_line    TYPE i.
    FIELD-SYMBOLS: <ls_column> TYPE ts_column,
                   <lv_value>  TYPE any,
                   <lt_out>    TYPE STANDARD TABLE,
                   <ls_out>    TYPE any,
                   <lv_line>   TYPE i.

    " 1 column = 1 row (as text). Empty side (inserted or deleted row) has no rows
    LOOP AT is_result-t_column ASSIGNING <ls_column>.
      ls_field-field = <ls_column>-label.

      " For popup with the value
      ls_desc = <ls_column>-fld_desc.
      IF ls_desc-name IS INITIAL.
        ls_desc-name = <ls_column>-name.
      ENDIF.
      IF ls_desc-label IS INITIAL.
        ls_desc-label = <ls_column>-label.
      ENDIF.

      lr_cell = get_cell( is_result = is_result
                          iv_row    = iv_row
                          is_column = <ls_column>
                          iv_old    = abap_true ).
      IF lr_cell IS NOT INITIAL.
        ASSIGN lr_cell->* TO <lv_value>.
        ls_field-value = _value_to_text( <lv_value> ).
        APPEND ls_field TO lt_old.
        APPEND lr_cell  TO lt_old_ref.
        APPEND ls_desc  TO lt_old_desc.
      ENDIF.

      lr_cell = get_cell( is_result = is_result
                          iv_row    = iv_row
                          is_column = <ls_column>
                          iv_old    = abap_false ).
      IF lr_cell IS NOT INITIAL.
        ASSIGN lr_cell->* TO <lv_value>.
        ls_field-value = _value_to_text( <lv_value> ).
        APPEND ls_field TO lt_new.
        APPEND lr_cell  TO lt_new_ref.
        APPEND ls_desc  TO lt_new_desc.
      ENDIF.
    ENDLOOP.

    GET REFERENCE OF lt_old INTO lr_old.
    GET REFERENCE OF lt_new INTO lr_new.
    rs_result = compare_values( ir_old = lr_old
                                ir_new = lr_new ).

    LOOP AT rs_result-t_column ASSIGNING <ls_column>.
      CASE <ls_column>-name.
        WHEN 'FIELD'.
          <ls_column>-label    = 'Field'(d07).
          <ls_column>-is_popup = abap_false.
        WHEN 'VALUE'.
          " Popup only for tables, ranges & texts (see can_show_cell)
          <ls_column>-label = 'Value'(d06).
      ENDCASE.
    ENDLOOP.

    " Typed values of every row (for the next drill down)
    ASSIGN rs_result-table->* TO <lt_out>.
    LOOP AT <lt_out> ASSIGNING <ls_out>.
      CLEAR ls_pair.

      ASSIGN COMPONENT mc_field-old_line OF STRUCTURE <ls_out> TO <lv_line>.
      lv_line = <lv_line>.
      IF lv_line > 0.
        READ TABLE lt_old_ref  INTO ls_pair-old      INDEX lv_line.
        READ TABLE lt_old_desc INTO ls_pair-fld_desc INDEX lv_line.
      ENDIF.

      ASSIGN COMPONENT mc_field-new_line OF STRUCTURE <ls_out> TO <lv_line>.
      lv_line = <lv_line>.
      IF lv_line > 0.
        READ TABLE lt_new_ref  INTO ls_pair-new      INDEX lv_line.
        READ TABLE lt_new_desc INTO ls_pair-fld_desc INDEX lv_line.
      ENDIF.

      APPEND ls_pair TO rs_result-t_pair.
    ENDLOOP.
  ENDMETHOD.

  METHOD drill_down.
    DATA lv_mode TYPE char1.
    DATA lr_old  TYPE REF TO data.
    DATA lr_new  TYPE REF TO data.

    CLEAR es_result.

    _get_drill( EXPORTING is_result = is_result
                          iv_row    = iv_row
                IMPORTING ev_mode   = lv_mode
                          er_old    = lr_old
                          er_new    = lr_new
                          ev_label  = ev_label ).
    CASE lv_mode.
      WHEN mc_drill-values.
        es_result = compare_values( ir_old   = lr_old
                                    ir_new   = lr_new
                                    iv_words = abap_true ).
      WHEN mc_drill-row.
        es_result = compare_row( is_result = is_result
                                 iv_row    = iv_row ).
    ENDCASE.
  ENDMETHOD.

  METHOD can_drill.
    DATA lv_mode TYPE char1.

    _get_drill( EXPORTING is_result = is_result
                          iv_row    = iv_row
                IMPORTING ev_mode   = lv_mode ).
    IF lv_mode <> mc_drill-none.
      rv_yes = abap_true.
    ENDIF.
  ENDMETHOD.

  METHOD _get_drill.
    DATA ls_pair    TYPE ts_pair.
    DATA ls_column  TYPE ts_column.
    DATA lr_old     TYPE REF TO data.
    DATA lr_new     TYPE REF TO data.
    DATA lv_count   TYPE i.
    DATA lv_complex TYPE abap_bool.
    DATA lv_num     TYPE string.
    FIELD-SYMBOLS: <lt_out>    TYPE STANDARD TABLE,
                   <ls_out>    TYPE any,
                   <lv_value>  TYPE any,
                   <lv_old>    TYPE any,
                   <lv_new>    TYPE any,
                   <ls_column> TYPE ts_column.

    CLEAR: ev_mode,
           er_old,
           er_new,
           ev_label.

    CHECK is_result-table IS NOT INITIAL.
    ASSIGN is_result-table->* TO <lt_out>.
    READ TABLE <lt_out> ASSIGNING <ls_out> INDEX iv_row.
    CHECK sy-subrc = 0.

    " Only for changed, inserted or deleted rows
    ASSIGN COMPONENT mc_field-status OF STRUCTURE <ls_out> TO <lv_value>.
    CHECK <lv_value> <> mc_status-equal.

    " Row details -> typed values of 1 field
    IF is_result-t_pair IS NOT INITIAL.
      READ TABLE is_result-t_pair INTO ls_pair INDEX iv_row.
      CHECK sy-subrc = 0.
      CHECK _can_split( ir_old = ls_pair-old
                        ir_new = ls_pair-new ) = abap_true.

      ev_mode = mc_drill-values.
      er_old  = ls_pair-old.
      er_new  = ls_pair-new.

      ASSIGN COMPONENT 'FIELD_N' OF STRUCTURE <ls_out> TO <lv_value>.
      IF sy-subrc = 0 AND <lv_value> IS NOT INITIAL.
        ev_label = <lv_value>.
      ELSE.
        ASSIGN COMPONENT 'FIELD_O' OF STRUCTURE <ls_out> TO <lv_value>.
        IF sy-subrc = 0.
          ev_label = <lv_value>.
        ENDIF.
      ENDIF.
      RETURN.
    ENDIF.

    " Changed cells. At least 1 of them is a table or a text with several words
    LOOP AT is_result-t_column ASSIGNING <ls_column>.
      ASSIGN COMPONENT <ls_column>-old_fld OF STRUCTURE <ls_out> TO <lv_old>.
      ASSIGN COMPONENT <ls_column>-new_fld OF STRUCTURE <ls_out> TO <lv_new>.
      CHECK <lv_old> <> <lv_new>.
      lv_count = lv_count + 1.

      CHECK lv_complex <> abap_true.
      " Nested table or structure (as JSON)
      IF <ls_column>-is_deep <> abap_true.
        GET REFERENCE OF <lv_old> INTO lr_old.
        GET REFERENCE OF <lv_new> INTO lr_new.
        CHECK _can_split( ir_old = lr_old
                          ir_new = lr_new ) = abap_true.
      ENDIF.
      lv_complex = abap_true.
      ls_column  = <ls_column>.
    ENDLOOP.
    CHECK lv_complex = abap_true.

    IF lv_count = 1.
      " Only 1 changed cell -> compare it directly (no sense to show row details)
      ev_mode  = mc_drill-values.
      ev_label = ls_column-label.

      IF er_old IS SUPPLIED OR er_new IS SUPPLIED.
        er_old = get_cell( is_result = is_result
                           iv_row    = iv_row
                           is_column = ls_column
                           iv_old    = abap_true ).
        er_new = get_cell( is_result = is_result
                           iv_row    = iv_row
                           is_column = ls_column
                           iv_old    = abap_false ).
      ENDIF.

      " Line of text or table without structure
      CHECK lines( is_result-t_column ) > 1.
    ELSE.
      ev_mode = mc_drill-row.
    ENDIF.

    " Row number as in '#' column
    ASSIGN COMPONENT mc_field-old_line OF STRUCTURE <ls_out> TO <lv_value>.
    IF <lv_value> = 0.
      ASSIGN COMPONENT mc_field-new_line OF STRUCTURE <ls_out> TO <lv_value>.
    ENDIF.
    lv_num = <lv_value>.
    CONDENSE lv_num.
    CONCATENATE '#' lv_num INTO lv_num.

    IF ev_label IS INITIAL.
      ev_label = lv_num.
    ELSE.
      CONCATENATE lv_num ev_label INTO ev_label SEPARATED BY ` / `.
    ENDIF.
  ENDMETHOD.

  METHOD get_cell.
    DATA lv_line_fld TYPE lvc_fname.
    DATA lv_fld      TYPE lvc_fname.
    FIELD-SYMBOLS: <lt_out>  TYPE STANDARD TABLE,
                   <ls_out>  TYPE any,
                   <lv_line> TYPE i,
                   <lv_cell> TYPE any,
                   <lv_data> TYPE any.

    CHECK is_result-table IS NOT INITIAL.
    ASSIGN is_result-table->* TO <lt_out>.
    READ TABLE <lt_out> ASSIGNING <ls_out> INDEX iv_row.
    CHECK sy-subrc = 0.

    IF iv_old = abap_true.
      lv_line_fld = mc_field-old_line.
      lv_fld      = is_column-old_fld.
    ELSE.
      lv_line_fld = mc_field-new_line.
      lv_fld      = is_column-new_fld.
    ENDIF.

    " Inserted or deleted row -> no value
    ASSIGN COMPONENT lv_line_fld OF STRUCTURE <ls_out> TO <lv_line>.
    CHECK sy-subrc = 0 AND <lv_line> > 0.

    ASSIGN COMPONENT lv_fld OF STRUCTURE <ls_out> TO <lv_cell>.
    CHECK sy-subrc = 0.

    " Nested table or structure is shown as JSON
    IF is_column-is_deep = abap_true AND is_column-deep_type IS NOT INITIAL.
      CREATE DATA rr_cell TYPE HANDLE is_column-deep_type.
      ASSIGN rr_cell->* TO <lv_data>.
      zcl_eui_conv=>from_json(
       EXPORTING
        iv_json = <lv_cell>
        iv_mode = zcl_eui_conv=>mc_json_mode-safe
       IMPORTING
        ex_data = <lv_data> ).
      RETURN.
    ENDIF.

    GET REFERENCE OF <lv_cell> INTO rr_cell.
  ENDMETHOD.

  METHOD can_show_cell.
    DATA ls_pair     TYPE ts_pair.
    DATA lr_value    TYPE REF TO data.
    DATA lv_kind     TYPE char1.
    DATA lv_line_fld TYPE lvc_fname.
    DATA lv_fld      TYPE lvc_fname.
    FIELD-SYMBOLS: <lt_out>   TYPE STANDARD TABLE,
                   <ls_out>   TYPE any,
                   <lv_line>  TYPE i,
                   <lv_value> TYPE any.

    CHECK is_column-is_popup = abap_true.

    " Row details -> typed value of the field
    IF is_result-t_pair IS NOT INITIAL.
      READ TABLE is_result-t_pair INTO ls_pair INDEX iv_row.
      CHECK sy-subrc = 0.
      IF iv_old = abap_true.
        lr_value = ls_pair-old.
      ELSE.
        lr_value = ls_pair-new.
      ENDIF.
      CHECK lr_value IS NOT INITIAL.

      ASSIGN lr_value->* TO <lv_value>.
      DESCRIBE FIELD <lv_value> TYPE lv_kind.
      CHECK ( lv_kind = 'h' OR lv_kind = 'g' ) AND <lv_value> IS NOT INITIAL.
      rv_yes = abap_true.
      RETURN.
    ENDIF.

    CHECK is_result-table IS NOT INITIAL.
    ASSIGN is_result-table->* TO <lt_out>.
    READ TABLE <lt_out> ASSIGNING <ls_out> INDEX iv_row.
    CHECK sy-subrc = 0.

    IF iv_old = abap_true.
      lv_line_fld = mc_field-old_line.
      lv_fld      = is_column-old_fld.
    ELSE.
      lv_line_fld = mc_field-new_line.
      lv_fld      = is_column-new_fld.
    ENDIF.

    " Empty side of inserted or deleted row, or empty value
    ASSIGN COMPONENT lv_line_fld OF STRUCTURE <ls_out> TO <lv_line>.
    CHECK sy-subrc = 0 AND <lv_line> > 0.
    ASSIGN COMPONENT lv_fld OF STRUCTURE <ls_out> TO <lv_value>.
    CHECK sy-subrc = 0 AND <lv_value> IS NOT INITIAL.
    rv_yes = abap_true.
  ENDMETHOD.

  METHOD get_cell_value.
    DATA ls_pair  TYPE ts_pair.
    DATA lv_name  TYPE string.
    DATA lv_label TYPE string.
    FIELD-SYMBOLS <lv_value> TYPE any.

    CLEAR: er_value,
           es_fld_desc.

    IF is_result-t_pair IS NOT INITIAL.
      " Row details -> typed value of the field
      READ TABLE is_result-t_pair INTO ls_pair INDEX iv_row.
      CHECK sy-subrc = 0.
      IF iv_old = abap_true.
        er_value = ls_pair-old.
      ELSE.
        er_value = ls_pair-new.
      ENDIF.
      es_fld_desc = ls_pair-fld_desc.
    ELSE.
      er_value = get_cell( is_result = is_result
                           iv_row    = iv_row
                           is_column = is_column
                           iv_old    = iv_old ).
      es_fld_desc = is_column-fld_desc.
    ENDIF.
    CHECK er_value IS NOT INITIAL.

    lv_label = es_fld_desc-label.
    IF lv_label IS INITIAL.
      lv_label = is_column-label.
    ENDIF.

    " No option declaration (nested levels) -> description by data
    IF es_fld_desc-ui_type IS INITIAL.
      lv_name = es_fld_desc-name.
      IF lv_name IS INITIAL.
        lv_name = is_column-name.
      ENDIF.
      IF lv_name IS INITIAL.
        lv_name = 'VALUE'.
      ENDIF.

      ASSIGN er_value->* TO <lv_value>.
      es_fld_desc = zcl_eui_type=>get_field_desc( iv_field_name = lv_name
                                                  iv_data       = <lv_value> ).
    ENDIF.
    es_fld_desc-label = lv_label.
  ENDMETHOD.

  METHOD _set_labels.
    DATA lt_sub_fdesc TYPE zcl_eui_type=>tt_field_desc.
    DATA ls_sub_fdesc TYPE zcl_eui_type=>ts_field_desc.
    FIELD-SYMBOLS <ls_column> TYPE ts_column.

    CHECK is_field_desc IS NOT INITIAL.

    " Elementary value or memo text
    IF is_field_desc-sub_fdesc IS INITIAL.
      LOOP AT ct_column ASSIGNING <ls_column> WHERE name IS INITIAL.
        <ls_column>-fld_desc = is_field_desc.
        CHECK is_field_desc-label IS NOT INITIAL.
        <ls_column>-label = is_field_desc-label.
      ENDLOOP.
      RETURN.
    ENDIF.

    " Table -> labels of components
    zcl_eui_conv=>from_json(
     EXPORTING
      iv_json = is_field_desc-sub_fdesc
      iv_mode = zcl_eui_conv=>mc_json_mode-safe
     IMPORTING
      ex_data = lt_sub_fdesc ).

    LOOP AT ct_column ASSIGNING <ls_column>.
      READ TABLE lt_sub_fdesc INTO ls_sub_fdesc
       WITH TABLE KEY name = <ls_column>-name.
      CHECK sy-subrc = 0.
      <ls_column>-fld_desc = ls_sub_fdesc.

      CHECK ls_sub_fdesc-label IS NOT INITIAL.
      <ls_column>-label = ls_sub_fdesc-label.
    ENDLOOP.
  ENDMETHOD.

  METHOD _can_split.
    DATA lv_kind     TYPE char1.
    DATA lv_old_text TYPE string.
    DATA lv_new_text TYPE string.
    FIELD-SYMBOLS: <lv_old> TYPE any,
                   <lv_new> TYPE any.

    " Both values have the same type
    IF ir_old IS NOT INITIAL.
      ASSIGN ir_old->* TO <lv_old>.
      DESCRIBE FIELD <lv_old> TYPE lv_kind.
    ENDIF.
    IF ir_new IS NOT INITIAL.
      ASSIGN ir_new->* TO <lv_new>.
      DESCRIBE FIELD <lv_new> TYPE lv_kind.
    ENDIF.

    CASE lv_kind.
      WHEN 'h' OR 'u' OR 'v'.
        rv_yes = abap_true.

        " New or deleted text -> all words are new or deleted (nothing to compare)
      WHEN 'g' OR 'C'.
        CHECK <lv_old> IS ASSIGNED AND <lv_new> IS ASSIGNED.
        lv_old_text = <lv_old>.
        lv_new_text = <lv_new>.
        CHECK lv_old_text IS NOT INITIAL AND lv_new_text IS NOT INITIAL.

        IF lv_old_text CA cl_abap_char_utilities=>newline OR lv_old_text CS ` ` OR
           lv_new_text CA cl_abap_char_utilities=>newline OR lv_new_text CS ` `.
          rv_yes = abap_true.
        ENDIF.
    ENDCASE.
  ENDMETHOD.

  METHOD _get_columns.
    DATA lv_kind   TYPE char1.
    DATA lr_sample TYPE REF TO data.
    DATA lo_struc  TYPE REF TO cl_abap_structdescr.
    DATA lt_name   TYPE stringtab.
    DATA lv_name   TYPE string.
    DATA lv_num    TYPE n LENGTH 3.
    DATA lo_table  TYPE REF TO cl_abap_tabledescr.
    DATA ls_key    TYPE abap_keydescr.
    FIELD-SYMBOLS: <lv_value>  TYPE any,
                   <lt_table>  TYPE ANY TABLE,
                   <ls_sample> TYPE any,
                   <lv_comp>   TYPE any,
                   <ls_column> TYPE ts_column.

    CHECK ir_value IS NOT INITIAL.
    ASSIGN ir_value->* TO <lv_value>.

    " Line of table or the value itself
    DESCRIBE FIELD <lv_value> TYPE lv_kind.
    IF lv_kind = 'h'.
      ASSIGN <lv_value> TO <lt_table>.
      CREATE DATA lr_sample LIKE LINE OF <lt_table>.
      lo_table ?= cl_abap_typedescr=>describe_by_data( <lt_table> ).
    ELSE.
      lr_sample = ir_value.
    ENDIF.
    ASSIGN lr_sample->* TO <ls_sample>.

    DESCRIBE FIELD <ls_sample> TYPE lv_kind.
    IF lv_kind = 'u' OR lv_kind = 'v'.
      lo_struc ?= cl_abap_typedescr=>describe_by_data( <ls_sample> ).
      lt_name = _get_comp_names( lo_struc ).

      LOOP AT lt_name INTO lv_name.
        ASSIGN COMPONENT lv_name OF STRUCTURE <ls_sample> TO <lv_comp>.
        CHECK sy-subrc = 0.
        _add_column( EXPORTING iv_name   = lv_name
                               iv_value  = <lv_comp>
                     CHANGING  ct_column = rt_column ).
      ENDLOOP.
    ELSE.
      " Elementary or memo text (1 line = 1 row)
      _add_column( EXPORTING iv_name   = ''
                             iv_value  = <ls_sample>
                   CHANGING  ct_column = rt_column ).

      " Text split into words -> 1 word = 1 row
      IF iv_words = abap_true AND lv_kind = 'C' AND lo_table IS INITIAL.
        READ TABLE rt_column ASSIGNING <ls_column> INDEX 1.
        <ls_column>-type = cl_abap_elemdescr=>get_string( ).
      ENDIF.
    ENDIF.

    " Key to match rows: user defined table key or all flat columns
    IF lo_table IS NOT INITIAL AND lo_table->key_defkind = cl_abap_tabledescr=>keydefkind_user.
      LOOP AT lo_table->key INTO ls_key.
        LOOP AT rt_column ASSIGNING <ls_column> WHERE name = ls_key-name.
          <ls_column>-is_key = abap_true.
        ENDLOOP.
      ENDLOOP.
    ENDIF.
    READ TABLE rt_column TRANSPORTING NO FIELDS WITH KEY is_key = abap_true.
    IF sy-subrc <> 0.
      LOOP AT rt_column ASSIGNING <ls_column> WHERE is_deep <> abap_true.
        <ls_column>-is_key = abap_true.
      ENDLOOP.
    ENDIF.

    " Unique field names in result table (<= 30 chars)
    LOOP AT rt_column ASSIGNING <ls_column>.
      lv_num = sy-tabix.
      IF <ls_column>-name IS INITIAL.
        lv_name = 'VALUE'.
      ELSEIF strlen( <ls_column>-name ) > 28.
        CONCATENATE 'C' lv_num INTO lv_name.
      ELSE.
        lv_name = <ls_column>-name.
      ENDIF.
      CONCATENATE lv_name '_O' INTO <ls_column>-old_fld.
      CONCATENATE lv_name '_N' INTO <ls_column>-new_fld.
    ENDLOOP.
  ENDMETHOD.

  METHOD _add_column.
    DATA ls_column TYPE ts_column.
    DATA lv_kind   TYPE char1.
    DATA lo_elem   TYPE REF TO cl_abap_elemdescr.
    DATA ls_dfies  TYPE dfies.

    ls_column-name  = iv_name.
    ls_column-label = iv_name.

    DESCRIBE FIELD iv_value TYPE lv_kind.
    CASE lv_kind.
      WHEN 'h' OR 'u' OR 'v' OR 'l' OR 'r'.
        ls_column-is_deep = abap_true.
        ls_column-type    = cl_abap_elemdescr=>get_string( ).
        " To restore the value from JSON (compare cell values)
        IF lv_kind = 'h' OR lv_kind = 'u' OR lv_kind = 'v'.
          ls_column-deep_type ?= cl_abap_typedescr=>describe_by_data( iv_value ).
        ENDIF.
        " Nested table or range
        IF lv_kind = 'h'.
          ls_column-is_popup = abap_true.
        ENDIF.

      WHEN OTHERS.
        ls_column-type ?= cl_abap_typedescr=>describe_by_data( iv_value ).

        " Memo text in table (Not a line or a word of the value itself)
        IF lv_kind = 'g' AND iv_name IS NOT INITIAL.
          ls_column-is_popup = abap_true.
        ENDIF.

        " Label from dictionary
        lo_elem ?= ls_column-type.
        IF lo_elem->is_ddic_type( ) = abap_true.
          lo_elem->get_ddic_field(
            RECEIVING  p_flddescr = ls_dfies
            EXCEPTIONS OTHERS     = 1 ).
          IF sy-subrc = 0.
            IF ls_dfies-scrtext_m IS NOT INITIAL.
              ls_column-label = ls_dfies-scrtext_m.
            ELSEIF ls_dfies-fieldtext IS NOT INITIAL.
              ls_column-label = ls_dfies-fieldtext.
            ENDIF.
          ENDIF.
        ENDIF.
    ENDCASE.

    IF ls_column-label IS INITIAL.
      ls_column-label = 'Value'(d06).
    ENDIF.

    APPEND ls_column TO ct_column.
  ENDMETHOD.

  METHOD _get_comp_names.
    DATA lt_comp TYPE abap_component_tab.
    DATA lt_sub  TYPE stringtab.
    DATA lv_name TYPE string.
    DATA lo_sub  TYPE REF TO cl_abap_structdescr.
    FIELD-SYMBOLS <ls_comp> LIKE LINE OF lt_comp.

    lt_comp = io_struc->get_components( ).
    LOOP AT lt_comp ASSIGNING <ls_comp>.
      IF <ls_comp>-as_include = abap_true.
        lo_sub ?= <ls_comp>-type.
        lt_sub = _get_comp_names( lo_sub ).
        APPEND LINES OF lt_sub TO rt_name.
        CONTINUE.
      ENDIF.

      lv_name = <ls_comp>-name.
      APPEND lv_name TO rt_name.
    ENDLOOP.
  ENDMETHOD.

  METHOD _get_rows.
    DATA lv_kind  TYPE char1.
    DATA ls_row   TYPE ts_row.
    DATA lv_text  TYPE string.
    DATA lr_cell  TYPE REF TO data.
    FIELD-SYMBOLS: <lv_value>  TYPE any,
                   <lt_table>  TYPE ANY TABLE,
                   <ls_row>    TYPE any,
                   <lv_line>   TYPE string,
                   <ls_column> TYPE ts_column,
                   <lv_cell>   TYPE any.

    CLEAR: et_row,
           ct_text_lines.
    CHECK ir_value IS NOT INITIAL.
    ASSIGN ir_value->* TO <lv_value>.

    DESCRIBE FIELD <lv_value> TYPE lv_kind.
    CASE lv_kind.
      WHEN 'h'.
        ASSIGN <lv_value> TO <lt_table>.
        LOOP AT <lt_table> ASSIGNING <ls_row>.
          CLEAR ls_row.
          GET REFERENCE OF <ls_row> INTO ls_row-ref.
          APPEND ls_row TO et_row.
        ENDLOOP.

        " Memo text -> 1 row per line. 1 line text -> 1 row per word
      WHEN 'g' OR 'C'.
        IF lv_kind = 'C' AND iv_words <> abap_true.
          ls_row-ref = ir_value.
          APPEND ls_row TO et_row.
        ELSE.
          lv_text = <lv_value>.
          REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf IN lv_text WITH cl_abap_char_utilities=>newline.
          SPLIT lv_text AT cl_abap_char_utilities=>newline INTO TABLE ct_text_lines.

          IF iv_words = abap_true AND lines( ct_text_lines ) <= 1.
            SPLIT lv_text AT space INTO TABLE ct_text_lines.
            DELETE ct_text_lines WHERE table_line IS INITIAL.
          ENDIF.

          " Fill table first & only then get references
          LOOP AT ct_text_lines ASSIGNING <lv_line>.
            CLEAR ls_row.
            GET REFERENCE OF <lv_line> INTO ls_row-ref.
            APPEND ls_row TO et_row.
          ENDLOOP.
        ENDIF.

      WHEN OTHERS.
        ls_row-ref = ir_value.
        APPEND ls_row TO et_row.
    ENDCASE.

    " Text of the whole row & of its key
    FIELD-SYMBOLS <ls_et_row> TYPE ts_row.
    LOOP AT et_row ASSIGNING <ls_et_row>.
      LOOP AT it_column ASSIGNING <ls_column>.
        lr_cell = _get_cell( ir_row    = <ls_et_row>-ref
                             is_column = <ls_column> ).
        CHECK lr_cell IS NOT INITIAL.
        ASSIGN lr_cell->* TO <lv_cell>.

        lv_text = _value_to_text( <lv_cell> ).
        IF sy-tabix = 1.
          <ls_et_row>-text = lv_text.
        ELSE.
          CONCATENATE <ls_et_row>-text lv_text INTO <ls_et_row>-text SEPARATED BY mc_separator.
        ENDIF.

        CHECK <ls_column>-is_key = abap_true.
        CONCATENATE <ls_et_row>-key lv_text INTO <ls_et_row>-key SEPARATED BY mc_separator.
      ENDLOOP.
    ENDLOOP.
  ENDMETHOD.

  METHOD _get_cell.
    FIELD-SYMBOLS: <ls_row>  TYPE any,
                   <lv_cell> TYPE any.

    IF is_column-name IS INITIAL.
      rr_cell = ir_row.
      RETURN.
    ENDIF.

    ASSIGN ir_row->* TO <ls_row>.
    ASSIGN COMPONENT is_column-name OF STRUCTURE <ls_row> TO <lv_cell>.
    CHECK sy-subrc = 0.
    GET REFERENCE OF <lv_cell> INTO rr_cell.
  ENDMETHOD.

  METHOD _value_to_text.
    DATA lv_kind TYPE char1.
    DATA lv_char TYPE c LENGTH 255.
    DATA lv_mask TYPE string.

    DESCRIBE FIELD iv_value TYPE lv_kind.
    CASE lv_kind.
        " Nested tables & structures
      WHEN 'h' OR 'u' OR 'v'.
        rv_text = zcl_eui_conv=>to_json( iv_value ).

        " References
      WHEN 'l' OR 'r'.
        CLEAR rv_text.

        " Texts as is
      WHEN 'g'.
        rv_text = iv_value.

        " Except conversion exits (Language key 'E' -> 'EN')
      WHEN 'C'.
        DESCRIBE FIELD iv_value EDIT MASK lv_mask.
        IF lv_mask IS INITIAL.
          rv_text = iv_value.
        ELSE.
          WRITE iv_value TO lv_char LEFT-JUSTIFIED.
          rv_text = lv_char.
        ENDIF.

        " Numbers, dates, times ... in user format
      WHEN OTHERS.
        WRITE iv_value TO lv_char LEFT-JUSTIFIED.
        rv_text = lv_char.
    ENDCASE.
  ENDMETHOD.

  METHOD _create_result_table.
    DATA lt_comp  TYPE abap_component_tab.
    DATA ls_comp  TYPE abap_componentdescr.
    DATA lo_struc TYPE REF TO cl_abap_structdescr.
    DATA lo_table TYPE REF TO cl_abap_tabledescr.
    DATA lo_error TYPE REF TO cx_root.
    FIELD-SYMBOLS <ls_column> TYPE ts_column.

    ls_comp-name = mc_field-status.
    ls_comp-type = cl_abap_elemdescr=>get_c( 1 ).
    APPEND ls_comp TO lt_comp.

    ls_comp-name = mc_field-old_line.
    ls_comp-type = cl_abap_elemdescr=>get_i( ).
    APPEND ls_comp TO lt_comp.

    LOOP AT it_column ASSIGNING <ls_column>.
      ls_comp-name = <ls_column>-old_fld.
      ls_comp-type = <ls_column>-type.
      APPEND ls_comp TO lt_comp.
    ENDLOOP.

    " Also separator between old & new parts
    ls_comp-name = mc_field-icon.
    ls_comp-type ?= cl_abap_typedescr=>describe_by_name( 'ICON_D' ).
    APPEND ls_comp TO lt_comp.

    ls_comp-name = mc_field-new_line.
    ls_comp-type = cl_abap_elemdescr=>get_i( ).
    APPEND ls_comp TO lt_comp.

    LOOP AT it_column ASSIGNING <ls_column>.
      ls_comp-name = <ls_column>-new_fld.
      ls_comp-type = <ls_column>-type.
      APPEND ls_comp TO lt_comp.
    ENDLOOP.

    " Cell styles (Not clickable icons)
    ls_comp-name = mc_field-style.
    ls_comp-type ?= cl_abap_typedescr=>describe_by_name( 'LVC_T_STYL' ).
    APPEND ls_comp TO lt_comp.

    TRY.
        lo_struc = cl_abap_structdescr=>create( lt_comp ).
        lo_table = cl_abap_tabledescr=>create( p_line_type = lo_struc ).
      CATCH cx_root INTO lo_error.                       "#EC CATCH_ALL
        zcx_eui_exception=>raise_sys_error( io_error = lo_error ).
    ENDTRY.

    CREATE DATA rr_table TYPE HANDLE lo_table.
  ENDMETHOD.

  METHOD _copy_cells.
    DATA lr_cell TYPE REF TO data.
    FIELD-SYMBOLS: <ls_column> TYPE ts_column,
                   <lv_src>    TYPE any,
                   <lv_dest>   TYPE any.

    CHECK ir_row IS NOT INITIAL.

    LOOP AT it_column ASSIGNING <ls_column>.
      IF iv_old = abap_true.
        ASSIGN COMPONENT <ls_column>-old_fld OF STRUCTURE cs_out TO <lv_dest>.
      ELSE.
        ASSIGN COMPONENT <ls_column>-new_fld OF STRUCTURE cs_out TO <lv_dest>.
      ENDIF.
      CHECK sy-subrc = 0.

      lr_cell = _get_cell( ir_row    = ir_row
                           is_column = <ls_column> ).
      CHECK lr_cell IS NOT INITIAL.
      ASSIGN lr_cell->* TO <lv_src>.

      IF <ls_column>-is_deep = abap_true.
        <lv_dest> = zcl_eui_conv=>to_json( <lv_src> ).
      ELSE.
        <lv_dest> = <lv_src>.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD compare.
    DATA lt_op     TYPE tt_line.
    DATA ls_op     TYPE ts_line.
    DATA lv_old_to TYPE i.
    DATA lv_new_to TYPE i.
    DATA lv_from   TYPE i VALUE 1.
    DATA lv_count  TYPE i.
    DATA lt_del    TYPE int4_table.
    DATA lt_ins    TYPE int4_table.
    FIELD-SYMBOLS: <lv_old> TYPE string,
                   <lv_new> TYPE string.

    lv_old_to = lines( it_old ).
    lv_new_to = lines( it_new ).

    " Common beginning
    DO.
      IF lv_from > lv_old_to OR lv_from > lv_new_to.
        EXIT.
      ENDIF.
      READ TABLE it_old ASSIGNING <lv_old> INDEX lv_from.
      READ TABLE it_new ASSIGNING <lv_new> INDEX lv_from.
      IF <lv_old> <> <lv_new>.
        EXIT.
      ENDIF.
      lv_from = lv_from + 1.
    ENDDO.

    " Common ending
    DO.
      IF lv_old_to < lv_from OR lv_new_to < lv_from.
        EXIT.
      ENDIF.
      READ TABLE it_old ASSIGNING <lv_old> INDEX lv_old_to.
      READ TABLE it_new ASSIGNING <lv_new> INDEX lv_new_to.
      IF <lv_old> <> <lv_new>.
        EXIT.
      ENDIF.
      lv_old_to = lv_old_to - 1.
      lv_new_to = lv_new_to - 1.
    ENDDO.

    " #1 Beginning
    ls_op-status = mc_status-equal.
    lv_count = lv_from - 1.
    DO lv_count TIMES.
      ls_op-old_line = ls_op-new_line = sy-index.
      APPEND ls_op TO lt_op.
    ENDDO.

    " #2 Middle part
    _get_lcs_ops( EXPORTING it_old      = it_old
                            it_new      = it_new
                            iv_old_from = lv_from
                            iv_old_to   = lv_old_to
                            iv_new_from = lv_from
                            iv_new_to   = lv_new_to
                  CHANGING  ct_op       = lt_op ).

    " #3 Ending
    ls_op-status   = mc_status-equal.
    ls_op-old_line = lv_old_to.
    ls_op-new_line = lv_new_to.
    lv_count = lines( it_old ) - lv_old_to.
    DO lv_count TIMES.
      ls_op-old_line = ls_op-old_line + 1.
      ls_op-new_line = ls_op-new_line + 1.
      APPEND ls_op TO lt_op.
    ENDDO.

    " Pair deleted & inserted lines as changed (side by side)
    LOOP AT lt_op INTO ls_op.
      CASE ls_op-status.
        WHEN mc_status-delete.
          APPEND ls_op-old_line TO lt_del.

        WHEN mc_status-insert.
          APPEND ls_op-new_line TO lt_ins.

        WHEN OTHERS.
          _flush( EXPORTING it_old_key = it_old_key
                            it_new_key = it_new_key
                  CHANGING  ct_del     = lt_del
                            ct_ins     = lt_ins
                            ct_line    = rt_line ).
          APPEND ls_op TO rt_line.
      ENDCASE.
    ENDLOOP.

    _flush( EXPORTING it_old_key = it_old_key
                      it_new_key = it_new_key
            CHANGING  ct_del     = lt_del
                      ct_ins     = lt_ins
                      ct_line    = rt_line ).
  ENDMETHOD.

  METHOD _get_lcs_ops.
    DATA lv_old_cnt TYPE i.
    DATA lv_new_cnt TYPE i.
    DATA lv_width   TYPE i.
    DATA lv_i       TYPE i.
    DATA lv_j       TYPE i.
    DATA lv_pos     TYPE i.
    DATA lv_down    TYPE i.
    DATA lv_right   TYPE i.
    DATA lv_diag    TYPE i.
    DATA lv_size    TYPE i.
    DATA lv_idx     TYPE i.
    DATA lt_dp      TYPE int4_table.
    DATA ls_op      TYPE ts_line.
    FIELD-SYMBOLS: <lv_old> TYPE string,
                   <lv_new> TYPE string,
                   <lv_dp>  TYPE i.

    lv_old_cnt = iv_old_to - iv_old_from + 1.
    lv_new_cnt = iv_new_to - iv_new_from + 1.
    IF lv_old_cnt < 0.
      lv_old_cnt = 0.
    ENDIF.
    IF lv_new_cnt < 0.
      lv_new_cnt = 0.
    ENDIF.

    " Too big -> all old lines deleted & all new lines inserted
    lv_size = lv_old_cnt * lv_new_cnt.
    IF lv_size = 0 OR lv_size > mc_max_matrix.
      ls_op-status = mc_status-delete.
      DO lv_old_cnt TIMES.
        ls_op-old_line = iv_old_from + sy-index - 1.
        APPEND ls_op TO ct_op.
      ENDDO.

      CLEAR ls_op.
      ls_op-status = mc_status-insert.
      DO lv_new_cnt TIMES.
        ls_op-new_line = iv_new_from + sy-index - 1.
        APPEND ls_op TO ct_op.
      ENDDO.
      RETURN.
    ENDIF.

    " Matrix (lv_old_cnt + 1) * (lv_new_cnt + 1). dp[i][j] = LCS of old[i..] & new[j..]
    lv_width = lv_new_cnt + 1.
    lv_size  = ( lv_old_cnt + 1 ) * lv_width.
    DO lv_size TIMES.
      APPEND 0 TO lt_dp.
    ENDDO.

    lv_i = lv_old_cnt - 1.
    WHILE lv_i >= 0.
      lv_idx = iv_old_from + lv_i.
      READ TABLE it_old ASSIGNING <lv_old> INDEX lv_idx.

      lv_j = lv_new_cnt - 1.
      WHILE lv_j >= 0.
        lv_idx = iv_new_from + lv_j.
        READ TABLE it_new ASSIGNING <lv_new> INDEX lv_idx.

        lv_pos = lv_i * lv_width + lv_j + 1.
        READ TABLE lt_dp ASSIGNING <lv_dp> INDEX lv_pos.

        IF <lv_old> = <lv_new>.
          lv_idx = lv_pos + lv_width + 1.
          READ TABLE lt_dp INTO lv_diag INDEX lv_idx.
          <lv_dp> = lv_diag + 1.
        ELSE.
          lv_idx = lv_pos + lv_width.
          READ TABLE lt_dp INTO lv_down  INDEX lv_idx.
          lv_idx = lv_pos + 1.
          READ TABLE lt_dp INTO lv_right INDEX lv_idx.
          IF lv_down >= lv_right.
            <lv_dp> = lv_down.
          ELSE.
            <lv_dp> = lv_right.
          ENDIF.
        ENDIF.

        lv_j = lv_j - 1.
      ENDWHILE.

      lv_i = lv_i - 1.
    ENDWHILE.

    " Backtrack
    lv_i = lv_j = 0.
    WHILE lv_i < lv_old_cnt AND lv_j < lv_new_cnt.
      lv_idx = iv_old_from + lv_i.
      READ TABLE it_old ASSIGNING <lv_old> INDEX lv_idx.
      lv_idx = iv_new_from + lv_j.
      READ TABLE it_new ASSIGNING <lv_new> INDEX lv_idx.

      CLEAR ls_op.
      IF <lv_old> = <lv_new>.
        ls_op-status   = mc_status-equal.
        ls_op-old_line = iv_old_from + lv_i.
        ls_op-new_line = iv_new_from + lv_j.
        lv_i = lv_i + 1.
        lv_j = lv_j + 1.
      ELSE.
        lv_pos = lv_i * lv_width + lv_j + 1.
        lv_idx = lv_pos + lv_width.
        READ TABLE lt_dp INTO lv_down  INDEX lv_idx.
        lv_idx = lv_pos + 1.
        READ TABLE lt_dp INTO lv_right INDEX lv_idx.
        IF lv_down >= lv_right.
          ls_op-status   = mc_status-delete.
          ls_op-old_line = iv_old_from + lv_i.
          lv_i = lv_i + 1.
        ELSE.
          ls_op-status   = mc_status-insert.
          ls_op-new_line = iv_new_from + lv_j.
          lv_j = lv_j + 1.
        ENDIF.
      ENDIF.
      APPEND ls_op TO ct_op.
    ENDWHILE.

    CLEAR ls_op.
    ls_op-status = mc_status-delete.
    WHILE lv_i < lv_old_cnt.
      ls_op-old_line = iv_old_from + lv_i.
      APPEND ls_op TO ct_op.
      lv_i = lv_i + 1.
    ENDWHILE.

    CLEAR ls_op.
    ls_op-status = mc_status-insert.
    WHILE lv_j < lv_new_cnt.
      ls_op-new_line = iv_new_from + lv_j.
      APPEND ls_op TO ct_op.
      lv_j = lv_j + 1.
    ENDWHILE.
  ENDMETHOD.

  METHOD _flush.
    DATA lt_op       TYPE tt_line.
    DATA ls_op       TYPE ts_line.
    DATA lt_del      TYPE int4_table.
    DATA lt_ins      TYPE int4_table.
    DATA lv_old_from TYPE i.
    DATA lv_old_to   TYPE i.
    DATA lv_new_from TYPE i.
    DATA lv_new_to   TYPE i.
    DATA lv_last     TYPE i.

    " Nothing to match
    IF it_old_key IS INITIAL OR it_new_key IS INITIAL OR ct_del IS INITIAL OR ct_ins IS INITIAL.
      _pair_lines( CHANGING ct_del  = ct_del
                            ct_ins  = ct_ins
                            ct_line = ct_line ).
      RETURN.
    ENDIF.

    " Deleted & inserted lines of 1 block are consecutive
    READ TABLE ct_del INTO lv_old_from INDEX 1.
    lv_last = lines( ct_del ).
    READ TABLE ct_del INTO lv_old_to INDEX lv_last.
    READ TABLE ct_ins INTO lv_new_from INDEX 1.
    lv_last = lines( ct_ins ).
    READ TABLE ct_ins INTO lv_new_to INDEX lv_last.
    CLEAR: ct_del,
           ct_ins.

    " LCS by key (e.g. country key) -> same key = changed line
    _get_lcs_ops( EXPORTING it_old      = it_old_key
                            it_new      = it_new_key
                            iv_old_from = lv_old_from
                            iv_old_to   = lv_old_to
                            iv_new_from = lv_new_from
                            iv_new_to   = lv_new_to
                  CHANGING  ct_op       = lt_op ).

    LOOP AT lt_op INTO ls_op.
      CASE ls_op-status.
        WHEN mc_status-delete.
          APPEND ls_op-old_line TO lt_del.

        WHEN mc_status-insert.
          APPEND ls_op-new_line TO lt_ins.

        WHEN OTHERS.
          _pair_lines( CHANGING ct_del  = lt_del
                                ct_ins  = lt_ins
                                ct_line = ct_line ).
          _add_line( EXPORTING iv_status = mc_status-change
                               iv_old    = ls_op-old_line
                               iv_new    = ls_op-new_line
                     CHANGING  ct_line   = ct_line ).
      ENDCASE.
    ENDLOOP.

    _pair_lines( CHANGING ct_del  = lt_del
                          ct_ins  = lt_ins
                          ct_line = ct_line ).
  ENDMETHOD.

  METHOD _pair_lines.
    DATA lv_count TYPE i.
    DATA lv_old   TYPE i.
    DATA lv_new   TYPE i.

    lv_count = lines( ct_del ).
    IF lv_count < lines( ct_ins ).
      lv_count = lines( ct_ins ).
    ENDIF.

    DO lv_count TIMES.
      CLEAR: lv_old,
             lv_new.
      READ TABLE ct_del INTO lv_old INDEX sy-index.
      READ TABLE ct_ins INTO lv_new INDEX sy-index.

      IF lv_old <> 0 AND lv_new <> 0.
        _add_line( EXPORTING iv_status = mc_status-change
                             iv_old    = lv_old
                             iv_new    = lv_new
                   CHANGING  ct_line   = ct_line ).
      ELSEIF lv_old <> 0.
        _add_line( EXPORTING iv_status = mc_status-delete
                             iv_old    = lv_old
                             iv_new    = 0
                   CHANGING  ct_line   = ct_line ).
      ELSE.
        _add_line( EXPORTING iv_status = mc_status-insert
                             iv_old    = 0
                             iv_new    = lv_new
                   CHANGING  ct_line   = ct_line ).
      ENDIF.
    ENDDO.

    CLEAR: ct_del,
           ct_ins.
  ENDMETHOD.

  METHOD _add_line.
    DATA ls_line TYPE ts_line.

    ls_line-status   = iv_status.
    ls_line-old_line = iv_old.
    ls_line-new_line = iv_new.
    APPEND ls_line TO ct_line.
  ENDMETHOD.

  METHOD show.
    DATA ls_result TYPE ts_result.
    DATA lo_error  TYPE REF TO zcx_eui_exception.

    TRY.
        ls_result = compare_values( ir_old        = ir_old
                                    ir_new        = ir_new
                                    is_field_desc = is_field_desc ).
      CATCH zcx_eui_exception INTO lo_error.
        MESSAGE lo_error TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
    ENDTRY.

    show_result( is_result    = ls_result
                 iv_title     = iv_title
                 iv_what      = is_field_desc-name
                 iv_old_title = iv_old_title
                 iv_new_title = iv_new_title ).
  ENDMETHOD.

  METHOD show_result.
    DATA lo_viewer TYPE REF TO lcl_diff_viewer.

    CREATE OBJECT lo_viewer
      EXPORTING
        is_result    = is_result
        iv_title     = iv_title
        iv_what      = iv_what
        iv_old_title = iv_old_title
        iv_new_title = iv_new_title.
    lo_viewer->show( ).
  ENDMETHOD.

  METHOD json_to_data.
    DATA lo_type TYPE REF TO cl_abap_datadescr.
    FIELD-SYMBOLS <lv_value> TYPE any.

    lo_type = zcl_eui_type=>create_type_descr( is_field_desc = is_field_desc ).
    CREATE DATA rr_data TYPE HANDLE lo_type.
    ASSIGN rr_data->* TO <lv_value>.

    zcl_eui_conv=>from_json(
     EXPORTING
      iv_json = iv_json
      iv_mode = zcl_eui_conv=>mc_json_mode-safe
     IMPORTING
      ex_data = <lv_value> ).
  ENDMETHOD.
ENDCLASS.

*&---------------------------------------------------------------------*
*&---------------------------------------------------------------------*

CLASS lcl_diff_viewer IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    ms_result    = is_result.
    mv_title     = iv_title.
    mv_what      = iv_what.
    mv_old_title = iv_old_title.
    mv_new_title = iv_new_title.
    mv_only_diff = mv_last_only_diff.
  ENDMETHOD.

  METHOD _fill_table.
    mr_table = ms_result-table.
    _set_hotspots( ).
  ENDMETHOD.

  METHOD _set_hotspots.
    DATA ls_style TYPE lvc_s_styl.
    DATA lv_row   TYPE i.
    DATA lv_yes   TYPE abap_bool.
    FIELD-SYMBOLS: <lt_out>    TYPE STANDARD TABLE,
                   <ls_out>    TYPE any,
                   <lt_style>  TYPE lvc_t_styl,
                   <ls_column> TYPE lcl_diff=>ts_column.

    ls_style-style = cl_gui_alv_grid=>mc_style_hotspot_no.

    ASSIGN mr_table->* TO <lt_out>.
    LOOP AT <lt_out> ASSIGNING <ls_out>.
      lv_row = sy-tabix.
      ASSIGN COMPONENT lcl_diff=>mc_field-style OF STRUCTURE <ls_out> TO <lt_style>.
      CHECK sy-subrc = 0.
      CLEAR <lt_style>.

      " Cells
      LOOP AT ms_result-t_column ASSIGNING <ls_column> WHERE is_popup = abap_true.
        IF lcl_diff=>can_show_cell( is_result = ms_result
                                    iv_row    = lv_row
                                    is_column = <ls_column>
                                    iv_old    = abap_true ) <> abap_true.
          ls_style-fieldname = <ls_column>-old_fld.
          INSERT ls_style INTO TABLE <lt_style>.
        ENDIF.

        IF lcl_diff=>can_show_cell( is_result = ms_result
                                    iv_row    = lv_row
                                    is_column = <ls_column>
                                    iv_old    = abap_false ) <> abap_true.
          ls_style-fieldname = <ls_column>-new_fld.
          INSERT ls_style INTO TABLE <lt_style>.
        ENDIF.
      ENDLOOP.

      " Compare icon
      TRY.
          lv_yes = lcl_diff=>can_drill( is_result = ms_result
                                        iv_row    = lv_row ).
        CATCH zcx_eui_exception.
          lv_yes = abap_true. " Show the error on click
      ENDTRY.
      CHECK lv_yes <> abap_true.

      ls_style-fieldname = lcl_diff=>mc_field-icon.
      INSERT ls_style INTO TABLE <lt_style>.
    ENDLOOP.
  ENDMETHOD.

  METHOD _show_cell.
    DATA lr_value    TYPE REF TO data.
    DATA ls_fld_desc TYPE zcl_eui_type=>ts_field_desc.
    DATA lr_fld_value TYPE REF TO lcl_editor=>ts_fld_value.
    DATA lo_error    TYPE REF TO zcx_eui_exception.

    CHECK lcl_diff=>can_show_cell( is_result = ms_result
                                   iv_row    = iv_row
                                   is_column = is_column
                                   iv_old    = iv_old ) = abap_true.
    TRY.
        lcl_diff=>get_cell_value( EXPORTING is_result   = ms_result
                                            iv_row      = iv_row
                                            is_column   = is_column
                                            iv_old      = iv_old
                                  IMPORTING er_value    = lr_value
                                            es_fld_desc = ls_fld_desc ).
      CATCH zcx_eui_exception INTO lo_error.
        MESSAGE lo_error TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
    ENDTRY.
    CHECK lr_value IS NOT INITIAL.

    CREATE DATA lr_fld_value.
    lr_fld_value->field_desc  = ls_fld_desc.
    lr_fld_value->cur_value   = lr_value.
    lr_fld_value->is_editable = abap_undefined. " Read only
    go_editor->show_value( lr_fld_value ).
  ENDMETHOD.

  METHOD _create_alv.
    super->_create_alv( iv_for_field = iv_for_field ).

    " Highlight the exact cells
    SET HANDLER _on_change_styles FOR mo_alv.

    " Columns hidden from the beginning
    FIELD-SYMBOLS <ls_column> TYPE lcl_diff=>ts_column.
    CLEAR mt_hidden.
    LOOP AT ms_result-t_column ASSIGNING <ls_column>.
      CHECK _is_hidden( <ls_column> ) = abap_true.
      APPEND <ls_column>-old_fld TO mt_hidden.
      APPEND <ls_column>-new_fld TO mt_hidden.
    ENDLOOP.
  ENDMETHOD.

  METHOD _on_change_styles.
    DATA lo_grid    TYPE REF TO cl_gui_alv_grid.
    DATA lo_style   TYPE REF TO zcl_eui_alv_style.
    DATA lo_error   TYPE REF TO cx_root.
    DATA ls_cell    TYPE lcl_diff=>ts_cell.
    DATA ls_prev    TYPE lcl_diff=>ts_cell.
    DATA lt_rows    TYPE zcl_eui_alv_style=>tt_row_info.
    DATA ls_row     TYPE zcl_eui_alv_style=>ts_row_info.
    DATA lt_columns TYPE zcl_eui_alv_style=>tt_col_info.
    DATA ls_column  TYPE zcl_eui_alv_style=>ts_col_info.
    DATA lv_count   TYPE i.
    DATA lv_index   TYPE i.

    CHECK ms_result-t_cell IS NOT INITIAL.

    lo_grid = sender->get_grid( ).
    CHECK lo_grid IS NOT INITIAL.

    TRY.
        CREATE OBJECT lo_style
          EXPORTING
            io_grid = lo_grid.

        " 1 call per (row, style) with all its columns. Sorted by row style column
        lv_count = lines( ms_result-t_cell ).
        LOOP AT ms_result-t_cell INTO ls_cell.
          lv_index = sy-tabix.

          IF lt_columns IS NOT INITIAL AND
             ( ls_cell-row <> ls_prev-row OR ls_cell-style <> ls_prev-style ).
            CLEAR: lt_rows, ls_row.
            ls_row-row_id = ls_prev-row.
            ls_row-style  = ls_prev-style.
            INSERT ls_row INTO TABLE lt_rows.
            lo_style->set_style( it_rows    = lt_rows
                                 it_columns = lt_columns ).
            CLEAR lt_columns.
          ENDIF.

          CLEAR ls_column.
          ls_column-column = ls_cell-column.
          APPEND ls_column TO lt_columns.
          ls_prev = ls_cell.

          " Last one
          CHECK lv_index = lv_count.
          CLEAR: lt_rows, ls_row.
          ls_row-row_id = ls_cell-row.
          ls_row-style  = ls_cell-style.
          INSERT ls_row INTO TABLE lt_rows.
          lo_style->set_style( it_rows    = lt_rows
                               it_columns = lt_columns ).
        ENDLOOP.
      CATCH cx_root INTO lo_error.                       "#EC CATCH_ALL
        MESSAGE lo_error TYPE 'S' DISPLAY LIKE 'E'.
    ENDTRY.
  ENDMETHOD.

  METHOD _get_layout.
    DATA lv_text  TYPE string.
    DATA lv_what  TYPE string.
    DATA lt_part  TYPE stringtab.
    DATA lv_count TYPE i.
    DATA lv_max   TYPE i.

    rs_layout = super->_get_layout( ).
    rs_layout-stylefname = lcl_diff=>mc_field-style.

    " Field / row / column: old <-> new (Counts are in the toolbar)
    CONCATENATE mv_old_title ` <-> ` mv_new_title INTO lv_text.
    IF mv_what IS NOT INITIAL.
      lv_what = mv_what.

      " Title is short -> only the last part of a long path
      DESCRIBE FIELD rs_layout-grid_title LENGTH lv_max IN CHARACTER MODE.
      IF strlen( lv_what ) + strlen( lv_text ) + 2 > lv_max.
        SPLIT mv_what AT ` / ` INTO TABLE lt_part.
        lv_count = lines( lt_part ).
        READ TABLE lt_part INTO lv_what INDEX lv_count.
      ENDIF.

      CONCATENATE lv_what `: ` lv_text INTO lv_text.
    ENDIF.
    rs_layout-grid_title = lv_text.
  ENDMETHOD.

  METHOD _get_catalog.
    DATA lr_catalog TYPE REF TO lvc_s_fcat.
    FIELD-SYMBOLS <ls_column> TYPE lcl_diff=>ts_column.

    add_fcat_field lcl_diff=>mc_field-status ''.
    lr_catalog->tech = abap_true.

    add_fcat_field lcl_diff=>mc_field-old_line '#'.
    lr_catalog->no_zero   = abap_true.
    lr_catalog->outputlen = 4.                           "#EC NUMBER_OK
    lr_catalog->tooltip   = mv_old_title.

    LOOP AT ms_result-t_column ASSIGNING <ls_column>.
      add_fcat_field <ls_column>-old_fld <ls_column>-label.
      lr_catalog->tooltip = mv_old_title.
      lr_catalog->no_out  = _is_hidden( <ls_column> ).
      " Click -> table, range or memo text in popup
      lr_catalog->hotspot = <ls_column>-is_popup.
      IF <ls_column>-is_deep = abap_true OR <ls_column>-name IS INITIAL.
        lr_catalog->outputlen = 40.                      "#EC NUMBER_OK
      ENDIF.
    ENDLOOP.

    " Click -> compare cell values
    add_fcat_field lcl_diff=>mc_field-icon '---'.
    lr_catalog->icon      = abap_true.
    lr_catalog->hotspot   = abap_true.
    lr_catalog->tooltip   = 'Compare cell values'(d08).
    lr_catalog->outputlen = 3.                           "#EC NUMBER_OK

    add_fcat_field lcl_diff=>mc_field-new_line '#'.
    lr_catalog->no_zero   = abap_true.
    lr_catalog->outputlen = 4.                           "#EC NUMBER_OK
    lr_catalog->tooltip   = mv_new_title.

    LOOP AT ms_result-t_column ASSIGNING <ls_column>.
      add_fcat_field <ls_column>-new_fld <ls_column>-label.
      lr_catalog->tooltip = mv_new_title.
      lr_catalog->no_out  = _is_hidden( <ls_column> ).
      " Click -> table, range or memo text in popup
      lr_catalog->hotspot = <ls_column>-is_popup.
      IF <ls_column>-is_deep = abap_true OR <ls_column>-name IS INITIAL.
        lr_catalog->outputlen = 40.                      "#EC NUMBER_OK
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD _get_status.
    rs_status-title = mv_title.
  ENDMETHOD.

  METHOD _get_toolbar.
    FIELD-SYMBOLS <ls_button> LIKE LINE OF rt_toolbar.

    _add_toggle_button( EXPORTING iv_function = mc_button-only_diff
                                  iv_text     = 'Only differences'(d01)
                                  iv_on       = mv_only_diff
                        CHANGING  ct_toolbar  = rt_toolbar ).

    APPEND INITIAL LINE TO rt_toolbar ASSIGNING <ls_button>.
    <ls_button>-butn_type = cntb_btype_sep.

    IF ms_result-changed = 0 AND ms_result-inserted = 0 AND ms_result-deleted = 0.
      APPEND INITIAL LINE TO rt_toolbar ASSIGNING <ls_button>.
      <ls_button>-icon     = icon_okay.
      <ls_button>-text     = 'No differences'(d02).
      <ls_button>-disabled = abap_true.
      RETURN.
    ENDIF.

    _add_count( EXPORTING iv_icon    = icon_compare
                          iv_count   = ms_result-changed
                          iv_text    = 'changed'(d03)
                CHANGING  ct_toolbar = rt_toolbar ).
    _add_count( EXPORTING iv_icon    = icon_insert_row
                          iv_count   = ms_result-inserted
                          iv_text    = 'inserted'(d04)
                CHANGING  ct_toolbar = rt_toolbar ).
    _add_count( EXPORTING iv_icon    = icon_delete_row
                          iv_count   = ms_result-deleted
                          iv_text    = 'deleted'(d05)
                CHANGING  ct_toolbar = rt_toolbar ).
  ENDMETHOD.

  METHOD _add_count.
    DATA lv_num TYPE string.
    FIELD-SYMBOLS <ls_button> LIKE LINE OF ct_toolbar.

    CHECK iv_count > 0.
    lv_num = iv_count.

    APPEND INITIAL LINE TO ct_toolbar ASSIGNING <ls_button>.
    <ls_button>-icon = iv_icon.
    CONCATENATE lv_num iv_text INTO <ls_button>-text SEPARATED BY space.
    <ls_button>-quickinfo = <ls_button>-text.
    <ls_button>-disabled  = abap_true.
  ENDMETHOD.

  METHOD _get_filter.
    FIELD-SYMBOLS <ls_filter> LIKE LINE OF rt_filter.
    CHECK mv_only_diff = abap_true.

    APPEND INITIAL LINE TO rt_filter ASSIGNING <ls_filter>.
    <ls_filter>-fieldname = lcl_diff=>mc_field-status.
    <ls_filter>-sign      = 'E'.
    <ls_filter>-option    = 'EQ'.
    <ls_filter>-low       = lcl_diff=>mc_status-equal.
  ENDMETHOD.

  METHOD _is_hidden.
    CHECK mv_only_diff = abap_true
      AND lines( ms_result-t_column ) > 1
      AND is_column-is_diff <> abap_true.
    rv_yes = abap_true.
  ENDMETHOD.

  METHOD _on_user_command.
    CHECK e_ucomm = mc_button-only_diff.

    IF mv_only_diff = abap_true.
      mv_only_diff = abap_false.
    ELSE.
      mv_only_diff = abap_true.
    ENDIF.
    mv_last_only_diff = mv_only_diff.

    _apply_only_diff( sender ).
  ENDMETHOD.

  METHOD _apply_only_diff.
    DATA lt_catalog TYPE lvc_t_fcat.
    DATA lt_order   TYPE lvc_t_fcat.
    DATA lt_filter  TYPE lvc_t_filt.
    DATA lv_fld     TYPE lvc_fname.
    FIELD-SYMBOLS: <ls_column>  TYPE lcl_diff=>ts_column,
                   <ls_catalog> TYPE lvc_s_fcat.

    " Rows
    lt_filter = _get_filter( ).
    io_grid->set_filter_criteria( lt_filter ).

    " OFF -> show only columns hidden by this button. Columns hidden by the user stay hidden
    io_grid->get_frontend_fieldcatalog( IMPORTING et_fieldcatalog = lt_catalog ).
    LOOP AT mt_hidden INTO lv_fld.
      READ TABLE lt_catalog ASSIGNING <ls_catalog> WITH KEY fieldname = lv_fld.
      CHECK sy-subrc = 0.
      <ls_catalog>-no_out = abap_false.
    ENDLOOP.
    CLEAR mt_hidden.

    " ON -> hide equal columns
    LOOP AT ms_result-t_column ASSIGNING <ls_column>.
      CHECK _is_hidden( <ls_column> ) = abap_true.
      LOOP AT lt_catalog ASSIGNING <ls_catalog>
           WHERE fieldname = <ls_column>-old_fld OR fieldname = <ls_column>-new_fld.
        CHECK <ls_catalog>-no_out <> abap_true.
        <ls_catalog>-no_out = abap_true.
        APPEND <ls_catalog>-fieldname TO mt_hidden.
      ENDLOOP.
    ENDLOOP.

    " Order: the frontend numbers only visible columns, hidden ones still have old positions.
    " Otherwise returned columns are mixed with others (even on the other side of the icon)
    lt_order = _get_catalog( ).
    LOOP AT lt_catalog ASSIGNING <ls_catalog>.
      READ TABLE lt_order TRANSPORTING NO FIELDS WITH KEY fieldname = <ls_catalog>-fieldname.
      IF sy-subrc = 0.
        <ls_catalog>-col_pos = sy-tabix.
      ELSE.
        <ls_catalog>-col_pos = lines( lt_order ) + 1. " Not displayed (_STYLE)
      ENDIF.
    ENDLOOP.
    io_grid->set_frontend_fieldcatalog( lt_catalog ).

    io_grid->refresh_table_display( ).
    io_grid->set_toolbar_interactive( ).
  ENDMETHOD.

  METHOD _on_hotspot_click.
    DATA ls_result TYPE lcl_diff=>ts_result.
    DATA lv_label  TYPE string.
    DATA lv_title  TYPE string.
    DATA lv_what   TYPE string.
    DATA lo_error  TYPE REF TO zcx_eui_exception.
    DATA lv_row    TYPE i.
    FIELD-SYMBOLS <ls_column> TYPE lcl_diff=>ts_column.

    lv_row = e_row_id-index.

    " Old or new value -> show it
    LOOP AT ms_result-t_column ASSIGNING <ls_column>
         WHERE old_fld = e_column_id-fieldname OR new_fld = e_column_id-fieldname.
      IF <ls_column>-old_fld = e_column_id-fieldname.
        _show_cell( iv_row    = lv_row
                    is_column = <ls_column>
                    iv_old    = abap_true ).
      ELSE.
        _show_cell( iv_row    = lv_row
                    is_column = <ls_column>
                    iv_old    = abap_false ).
      ENDIF.
      RETURN.
    ENDLOOP.

    " Icon -> compare old & new values
    CHECK e_column_id-fieldname = lcl_diff=>mc_field-icon.

    TRY.
        lcl_diff=>drill_down( EXPORTING is_result = ms_result
                                        iv_row    = lv_row
                              IMPORTING es_result = ls_result
                                        ev_label  = lv_label ).
      CATCH zcx_eui_exception INTO lo_error.
        MESSAGE lo_error TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
    ENDTRY.

    IF ls_result-table IS INITIAL.
      MESSAGE 'Simple values. Nothing more to compare'(d09) TYPE 'S'.
      RETURN.
    ENDIF.

    CONCATENATE mv_title ` / ` lv_label INTO lv_title.
    IF mv_what IS INITIAL.
      lv_what = lv_label.
    ELSE.
      CONCATENATE mv_what ` / ` lv_label INTO lv_what.
    ENDIF.

    lcl_diff=>show_result( is_result    = ls_result
                           iv_title     = lv_title
                           iv_what      = lv_what
                           iv_old_title = mv_old_title
                           iv_new_title = mv_new_title ).
  ENDMETHOD.
ENDCLASS.
