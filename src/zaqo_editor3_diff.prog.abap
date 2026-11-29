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
        name    TYPE string,    " Component name. Empty = whole row (elementary)
        label   TYPE string,
        old_fld TYPE lvc_fname,
        new_fld TYPE lvc_fname,
        type    TYPE REF TO cl_abap_datadescr,
        is_deep TYPE abap_bool, " Shown as JSON
      END OF ts_column,
      tt_column TYPE STANDARD TABLE OF ts_column WITH DEFAULT KEY,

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
        changed  TYPE i,
        inserted TYPE i,
        deleted  TYPE i,
      END OF ts_result.

    CLASS-METHODS:
      " Line based diff (LCS)
      compare
        IMPORTING it_old         TYPE stringtab
                  it_new         TYPE stringtab
        RETURNING VALUE(rt_line) TYPE tt_line,

      " Cell based diff of 2 values with the same type
      compare_values
        IMPORTING ir_old           TYPE REF TO data
                  ir_new           TYPE REF TO data
        RETURNING VALUE(rs_result) TYPE ts_result
        RAISING   zcx_eui_exception,

      " compare_values( ) + popup
      show
        IMPORTING ir_old       TYPE REF TO data
                  ir_new       TYPE REF TO data
                  iv_title     TYPE csequence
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
        ref  TYPE REF TO data,   " Row of table (or the value itself)
      END OF ts_row,
      tt_row TYPE STANDARD TABLE OF ts_row WITH DEFAULT KEY.

    CONSTANTS:
      " Max size of LCS matrix. Otherwise compare line by line
      mc_max_matrix TYPE i VALUE 1000000,
      mc_separator  TYPE string VALUE ` | `.

    CLASS-METHODS:
      _get_columns
        IMPORTING ir_value         TYPE REF TO data
        RETURNING VALUE(rt_column) TYPE tt_column,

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
        IMPORTING it_old    TYPE stringtab
                  it_new    TYPE stringtab
                  iv_from   TYPE i
                  iv_old_to TYPE i
                  iv_new_to TYPE i
        CHANGING  ct_op     TYPE tt_line,

      _flush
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
                  iv_old_title TYPE csequence
                  iv_new_title TYPE csequence.

  PROTECTED SECTION.
    METHODS:
      _fill_table      REDEFINITION,
      _create_alv      REDEFINITION,
      _get_layout      REDEFINITION,
      _get_catalog     REDEFINITION,
      _get_status      REDEFINITION,
      _get_toolbar     REDEFINITION,
      _on_user_command REDEFINITION.

  PRIVATE SECTION.
    CONSTANTS:
      BEGIN OF mc_button,
        only_diff TYPE syucomm VALUE '_ONLY_DIFF',
      END OF mc_button.

    DATA:
      ms_result    TYPE lcl_diff=>ts_result,
      mv_title     TYPE string,
      mv_old_title TYPE string,
      mv_new_title TYPE string,
      mv_only_diff TYPE abap_bool.

    METHODS:
      _on_change_styles FOR EVENT change_styles OF zcl_eui_alv
        IMPORTING
          sender.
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
      rs_result-t_column = _get_columns( ir_new ).
    ELSE.
      rs_result-t_column = _get_columns( ir_old ).
    ENDIF.

    _get_rows( EXPORTING ir_value      = ir_old
                         it_column     = rs_result-t_column
               IMPORTING et_row        = lt_old_row
               CHANGING  ct_text_lines = lt_old_text ).
    _get_rows( EXPORTING ir_value      = ir_new
                         it_column     = rs_result-t_column
               IMPORTING et_row        = lt_new_row
               CHANGING  ct_text_lines = lt_new_text ).

    " Match rows by whole text
    LOOP AT lt_old_row INTO ls_row.
      APPEND ls_row-text TO lt_old_key.
    ENDLOOP.
    LOOP AT lt_new_row INTO ls_row.
      APPEND ls_row-text TO lt_new_key.
    ENDLOOP.
    lt_line = compare( it_old = lt_old_key
                       it_new = lt_new_key ).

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
          <lv_dest> = icon_change.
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
            ASSIGN COMPONENT <ls_column>-old_fld OF STRUCTURE <ls_out> TO <lv_old>.
            ASSIGN COMPONENT <ls_column>-new_fld OF STRUCTURE <ls_out> TO <lv_new>.
            lv_changed = abap_false.
            IF <lv_old> <> <lv_new>.
              lv_changed = abap_true.
            ENDIF.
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

  METHOD _get_columns.
    DATA lv_kind   TYPE char1.
    DATA lr_sample TYPE REF TO data.
    DATA lo_struc  TYPE REF TO cl_abap_structdescr.
    DATA lt_name   TYPE stringtab.
    DATA lv_name   TYPE string.
    DATA lv_num    TYPE n LENGTH 3.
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

      WHEN OTHERS.
        ls_column-type ?= cl_abap_typedescr=>describe_by_data( iv_value ).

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

        " Memo text -> 1 row per line
      WHEN 'g'.
        lv_text = <lv_value>.
        REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf IN lv_text WITH cl_abap_char_utilities=>newline.
        SPLIT lv_text AT cl_abap_char_utilities=>newline INTO TABLE ct_text_lines.

        " Fill table first & only then get references
        LOOP AT ct_text_lines ASSIGNING <lv_line>.
          CLEAR ls_row.
          GET REFERENCE OF <lv_line> INTO ls_row-ref.
          APPEND ls_row TO et_row.
        ENDLOOP.

      WHEN OTHERS.
        ls_row-ref = ir_value.
        APPEND ls_row TO et_row.
    ENDCASE.

    " Text of the whole row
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

    DESCRIBE FIELD iv_value TYPE lv_kind.
    CASE lv_kind.
        " Nested tables & structures
      WHEN 'h' OR 'u' OR 'v'.
        rv_text = zcl_eui_conv=>to_json( iv_value ).

        " References
      WHEN 'l' OR 'r'.
        CLEAR rv_text.

        " Texts as is
      WHEN 'g' OR 'C'.
        rv_text = iv_value.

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
    _get_lcs_ops( EXPORTING it_old    = it_old
                            it_new    = it_new
                            iv_from   = lv_from
                            iv_old_to = lv_old_to
                            iv_new_to = lv_new_to
                  CHANGING  ct_op     = lt_op ).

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
          _flush( CHANGING ct_del  = lt_del
                           ct_ins  = lt_ins
                           ct_line = rt_line ).
          APPEND ls_op TO rt_line.
      ENDCASE.
    ENDLOOP.

    _flush( CHANGING ct_del  = lt_del
                     ct_ins  = lt_ins
                     ct_line = rt_line ).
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

    lv_old_cnt = iv_old_to - iv_from + 1.
    lv_new_cnt = iv_new_to - iv_from + 1.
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
        ls_op-old_line = iv_from + sy-index - 1.
        APPEND ls_op TO ct_op.
      ENDDO.

      CLEAR ls_op.
      ls_op-status = mc_status-insert.
      DO lv_new_cnt TIMES.
        ls_op-new_line = iv_from + sy-index - 1.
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
      lv_idx = iv_from + lv_i.
      READ TABLE it_old ASSIGNING <lv_old> INDEX lv_idx.

      lv_j = lv_new_cnt - 1.
      WHILE lv_j >= 0.
        lv_idx = iv_from + lv_j.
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
      lv_idx = iv_from + lv_i.
      READ TABLE it_old ASSIGNING <lv_old> INDEX lv_idx.
      lv_idx = iv_from + lv_j.
      READ TABLE it_new ASSIGNING <lv_new> INDEX lv_idx.

      CLEAR ls_op.
      IF <lv_old> = <lv_new>.
        ls_op-status   = mc_status-equal.
        ls_op-old_line = iv_from + lv_i.
        ls_op-new_line = iv_from + lv_j.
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
          ls_op-old_line = iv_from + lv_i.
          lv_i = lv_i + 1.
        ELSE.
          ls_op-status   = mc_status-insert.
          ls_op-new_line = iv_from + lv_j.
          lv_j = lv_j + 1.
        ENDIF.
      ENDIF.
      APPEND ls_op TO ct_op.
    ENDWHILE.

    CLEAR ls_op.
    ls_op-status = mc_status-delete.
    WHILE lv_i < lv_old_cnt.
      ls_op-old_line = iv_from + lv_i.
      APPEND ls_op TO ct_op.
      lv_i = lv_i + 1.
    ENDWHILE.

    CLEAR ls_op.
    ls_op-status = mc_status-insert.
    WHILE lv_j < lv_new_cnt.
      ls_op-new_line = iv_from + lv_j.
      APPEND ls_op TO ct_op.
      lv_j = lv_j + 1.
    ENDWHILE.
  ENDMETHOD.

  METHOD _flush.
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
        ls_result = compare_values( ir_old = ir_old
                                    ir_new = ir_new ).
      CATCH zcx_eui_exception INTO lo_error.
        MESSAGE lo_error TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
    ENDTRY.

    DATA lo_viewer TYPE REF TO lcl_diff_viewer.
    CREATE OBJECT lo_viewer
      EXPORTING
        is_result    = ls_result
        iv_title     = iv_title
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
    mv_old_title = iv_old_title.
    mv_new_title = iv_new_title.
  ENDMETHOD.

  METHOD _fill_table.
    mr_table = ms_result-table.
  ENDMETHOD.

  METHOD _create_alv.
    super->_create_alv( iv_for_field = iv_for_field ).

    " Highlight the exact cells
    SET HANDLER _on_change_styles FOR mo_alv.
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
    DATA lv_text TYPE string.
    DATA lv_num  TYPE string.

    rs_layout = super->_get_layout( ).

    CONCATENATE mv_old_title ` <-> ` mv_new_title `: ` INTO lv_text.
    IF ms_result-changed = 0 AND ms_result-inserted = 0 AND ms_result-deleted = 0.
      CONCATENATE lv_text 'No differences'(d02) INTO lv_text.
    ELSE.
      lv_num = ms_result-changed.
      CONCATENATE lv_text lv_num INTO lv_text.
      CONCATENATE lv_text 'changed,'(d03) INTO lv_text SEPARATED BY space.
      lv_num = ms_result-inserted.
      CONCATENATE lv_text lv_num 'inserted,'(d04) INTO lv_text SEPARATED BY space.
      lv_num = ms_result-deleted.
      CONCATENATE lv_text lv_num 'deleted'(d05) INTO lv_text SEPARATED BY space.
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
      IF <ls_column>-is_deep = abap_true OR <ls_column>-name IS INITIAL.
        lr_catalog->outputlen = 40.                      "#EC NUMBER_OK
      ENDIF.
    ENDLOOP.

    add_fcat_field lcl_diff=>mc_field-icon '---'.
    lr_catalog->icon      = abap_true.
    lr_catalog->outputlen = 3.                           "#EC NUMBER_OK

    add_fcat_field lcl_diff=>mc_field-new_line '#'.
    lr_catalog->no_zero   = abap_true.
    lr_catalog->outputlen = 4.                           "#EC NUMBER_OK
    lr_catalog->tooltip   = mv_new_title.

    LOOP AT ms_result-t_column ASSIGNING <ls_column>.
      add_fcat_field <ls_column>-new_fld <ls_column>-label.
      lr_catalog->tooltip = mv_new_title.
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

    APPEND INITIAL LINE TO rt_toolbar ASSIGNING <ls_button>.
    <ls_button>-function  = mc_button-only_diff.
    <ls_button>-icon      = icon_filter.
    <ls_button>-text      = <ls_button>-quickinfo = 'Only differences'(d01).
    <ls_button>-butn_type = cntb_btype_check.
    <ls_button>-checked   = mv_only_diff.
  ENDMETHOD.

  METHOD _on_user_command.
    CHECK e_ucomm = mc_button-only_diff.

    IF mv_only_diff = abap_true.
      mv_only_diff = abap_false.
    ELSE.
      mv_only_diff = abap_true.
    ENDIF.

    DATA lt_filter TYPE lvc_t_filt.
    DATA ls_filter TYPE lvc_s_filt.
    IF mv_only_diff = abap_true.
      ls_filter-fieldname = lcl_diff=>mc_field-status.
      ls_filter-sign      = 'E'.
      ls_filter-option    = 'EQ'.
      ls_filter-low       = lcl_diff=>mc_status-equal.
      APPEND ls_filter TO lt_filter.
    ENDIF.

    sender->set_filter_criteria( lt_filter ).
    sender->refresh_table_display( ).
    sender->set_toolbar_interactive( ).
  ENDMETHOD.
ENDCLASS.
