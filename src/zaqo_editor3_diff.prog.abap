*&---------------------------------------------------------------------*
*& Side by side comparison of 2 values (history versions, other systems)
*&---------------------------------------------------------------------*

CLASS lcl_diff DEFINITION FINAL.
  PUBLIC SECTION.
    CONSTANTS:
      BEGIN OF mc_status,
        equal  TYPE char1 VALUE '=',
        insert TYPE char1 VALUE '+',
        delete TYPE char1 VALUE '-',
        change TYPE char1 VALUE '~',
      END OF mc_status.

    TYPES:
      BEGIN OF ts_line,
        icon      TYPE icon_d,
        status    TYPE char1,
        old_line  TYPE i,
        old_value TYPE string,
        new_line  TYPE i,
        new_value TYPE string,
        row_color TYPE char4,
      END OF ts_line,
      tt_line TYPE STANDARD TABLE OF ts_line WITH DEFAULT KEY.

    CLASS-METHODS:
      " Any value -> text lines (1 line per table row)
      to_lines
        IMPORTING ir_value       TYPE REF TO data
        RETURNING VALUE(rt_line) TYPE stringtab,

      " Line based diff (LCS)
      compare
        IMPORTING it_old         TYPE stringtab
                  it_new         TYPE stringtab
        RETURNING VALUE(rt_diff) TYPE tt_line,

      " Shortcut for to_lines( ) + compare( ) + popup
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
      BEGIN OF ts_op,
        status TYPE char1,
        old    TYPE i,
        new    TYPE i,
      END OF ts_op,
      tt_op TYPE STANDARD TABLE OF ts_op WITH DEFAULT KEY.

    CONSTANTS:
      " Max size of LCS matrix. Otherwise compare line by line
      mc_max_matrix TYPE i VALUE 1000000,
      mc_separator  TYPE string VALUE ` | `.

    CLASS-METHODS:
      _get_comp_names
        IMPORTING io_struc       TYPE REF TO cl_abap_structdescr
        RETURNING VALUE(rt_name) TYPE stringtab,

      _struc_to_text
        IMPORTING is_struc       TYPE any
                  it_name        TYPE stringtab
        RETURNING VALUE(rv_text) TYPE string,

      _value_to_text
        IMPORTING iv_value       TYPE any
        RETURNING VALUE(rv_text) TYPE string,

      _get_lcs_ops
        IMPORTING it_old       TYPE stringtab
                  it_new       TYPE stringtab
                  iv_from      TYPE i
                  iv_old_to    TYPE i
                  iv_new_to    TYPE i
        CHANGING  ct_op        TYPE tt_op,

      _flush
        IMPORTING it_old  TYPE stringtab
                  it_new  TYPE stringtab
        CHANGING  ct_del  TYPE int4_table
                  ct_ins  TYPE int4_table
                  ct_diff TYPE tt_line,

      _add_line
        IMPORTING iv_status TYPE char1
                  iv_old    TYPE i
                  iv_new    TYPE i
                  it_old    TYPE stringtab
                  it_new    TYPE stringtab
        CHANGING  ct_diff   TYPE tt_line.
ENDCLASS.

*&---------------------------------------------------------------------*
*&---------------------------------------------------------------------*

CLASS lcl_diff_viewer DEFINITION INHERITING FROM lcl_tab FINAL FRIENDS zcl_eui_event_caller.
  PUBLIC SECTION.
    METHODS:
      constructor
        IMPORTING it_diff      TYPE lcl_diff=>tt_line
                  iv_title     TYPE csequence
                  iv_old_title TYPE csequence
                  iv_new_title TYPE csequence.

  PROTECTED SECTION.
    METHODS:
      _fill_table      REDEFINITION,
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
      mt_diff      TYPE lcl_diff=>tt_line,
      mv_title     TYPE string,
      mv_old_title TYPE string,
      mv_new_title TYPE string,
      mv_only_diff TYPE abap_bool.
ENDCLASS.

*&---------------------------------------------------------------------*
*&---------------------------------------------------------------------*

CLASS lcl_diff IMPLEMENTATION.
  METHOD to_lines.
    DATA lv_kind  TYPE char1.
    DATA lr_row   TYPE REF TO data.
    DATA lo_struc TYPE REF TO cl_abap_structdescr.
    DATA lt_name  TYPE stringtab.
    DATA lv_text  TYPE string.
    FIELD-SYMBOLS: <lv_value> TYPE any,
                   <lt_table> TYPE ANY TABLE,
                   <ls_row>   TYPE any.

    CHECK ir_value IS NOT INITIAL.
    ASSIGN ir_value->* TO <lv_value>.

    DESCRIBE FIELD <lv_value> TYPE lv_kind.
    CASE lv_kind.
        " Tables & ranges
      WHEN 'h'.
        ASSIGN <lv_value> TO <lt_table>.
        CREATE DATA lr_row LIKE LINE OF <lt_table>.
        ASSIGN lr_row->* TO <ls_row>.

        DESCRIBE FIELD <ls_row> TYPE lv_kind.
        IF lv_kind = 'u' OR lv_kind = 'v'.
          lo_struc ?= cl_abap_typedescr=>describe_by_data( <ls_row> ).
          lt_name = _get_comp_names( lo_struc ).

          " Header (always equal, but shows the columns)
          CONCATENATE LINES OF lt_name INTO lv_text SEPARATED BY mc_separator.
          APPEND lv_text TO rt_line.

          LOOP AT <lt_table> ASSIGNING <ls_row>.
            lv_text = _struc_to_text( is_struc = <ls_row>
                                      it_name  = lt_name ).
            APPEND lv_text TO rt_line.
          ENDLOOP.
        ELSE.
          LOOP AT <lt_table> ASSIGNING <ls_row>.
            lv_text = _value_to_text( <ls_row> ).
            APPEND lv_text TO rt_line.
          ENDLOOP.
        ENDIF.

        " Structures
      WHEN 'u' OR 'v'.
        lo_struc ?= cl_abap_typedescr=>describe_by_data( <lv_value> ).
        lt_name = _get_comp_names( lo_struc ).
        lv_text = _struc_to_text( is_struc = <lv_value>
                                  it_name  = lt_name ).
        APPEND lv_text TO rt_line.

        " Memo texts
      WHEN 'g'.
        lv_text = <lv_value>.
        REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf IN lv_text WITH cl_abap_char_utilities=>newline.
        SPLIT lv_text AT cl_abap_char_utilities=>newline INTO TABLE rt_line.

        " Parameters
      WHEN OTHERS.
        lv_text = _value_to_text( <lv_value> ).
        APPEND lv_text TO rt_line.
    ENDCASE.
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

  METHOD _struc_to_text.
    DATA lv_name  TYPE string.
    DATA lv_value TYPE string.
    FIELD-SYMBOLS <lv_comp> TYPE any.

    LOOP AT it_name INTO lv_name.
      ASSIGN COMPONENT lv_name OF STRUCTURE is_struc TO <lv_comp>.
      CHECK sy-subrc = 0.

      lv_value = _value_to_text( <lv_comp> ).
      IF sy-tabix = 1.
        rv_text = lv_value.
      ELSE.
        CONCATENATE rv_text lv_value INTO rv_text SEPARATED BY mc_separator.
      ENDIF.
    ENDLOOP.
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

  METHOD compare.
    DATA lt_op     TYPE tt_op.
    DATA ls_op     TYPE ts_op.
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
      ls_op-old = ls_op-new = sy-index.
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
    ls_op-status = mc_status-equal.
    ls_op-old    = lv_old_to.
    ls_op-new    = lv_new_to.
    lv_count = lines( it_old ) - lv_old_to.
    DO lv_count TIMES.
      ls_op-old = ls_op-old + 1.
      ls_op-new = ls_op-new + 1.
      APPEND ls_op TO lt_op.
    ENDDO.

    " Pair deleted & inserted lines as changed (side by side)
    LOOP AT lt_op INTO ls_op.
      CASE ls_op-status.
        WHEN mc_status-delete.
          APPEND ls_op-old TO lt_del.

        WHEN mc_status-insert.
          APPEND ls_op-new TO lt_ins.

        WHEN OTHERS.
          _flush( EXPORTING it_old  = it_old
                            it_new  = it_new
                  CHANGING  ct_del  = lt_del
                            ct_ins  = lt_ins
                            ct_diff = rt_diff ).
          _add_line( EXPORTING iv_status = mc_status-equal
                               iv_old    = ls_op-old
                               iv_new    = ls_op-new
                               it_old    = it_old
                               it_new    = it_new
                     CHANGING  ct_diff   = rt_diff ).
      ENDCASE.
    ENDLOOP.

    _flush( EXPORTING it_old  = it_old
                      it_new  = it_new
            CHANGING  ct_del  = lt_del
                      ct_ins  = lt_ins
                      ct_diff = rt_diff ).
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
    DATA ls_op      TYPE ts_op.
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
        ls_op-old = iv_from + sy-index - 1.
        APPEND ls_op TO ct_op.
      ENDDO.

      CLEAR ls_op.
      ls_op-status = mc_status-insert.
      DO lv_new_cnt TIMES.
        ls_op-new = iv_from + sy-index - 1.
        APPEND ls_op TO ct_op.
      ENDDO.
      RETURN.
    ENDIF.

    " Matrix (lv_old_cnt + 1) * (lv_new_cnt + 1). dp[i][j] = LCS of old[i..] & new[j..]
    lv_width = lv_new_cnt + 1.
    lv_size = ( lv_old_cnt + 1 ) * lv_width.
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
        ls_op-status = mc_status-equal.
        ls_op-old    = iv_from + lv_i.
        ls_op-new    = iv_from + lv_j.
        lv_i = lv_i + 1.
        lv_j = lv_j + 1.
      ELSE.
        lv_pos = lv_i * lv_width + lv_j + 1.
        lv_idx = lv_pos + lv_width.
        READ TABLE lt_dp INTO lv_down  INDEX lv_idx.
        lv_idx = lv_pos + 1.
        READ TABLE lt_dp INTO lv_right INDEX lv_idx.
        IF lv_down >= lv_right.
          ls_op-status = mc_status-delete.
          ls_op-old    = iv_from + lv_i.
          lv_i = lv_i + 1.
        ELSE.
          ls_op-status = mc_status-insert.
          ls_op-new    = iv_from + lv_j.
          lv_j = lv_j + 1.
        ENDIF.
      ENDIF.
      APPEND ls_op TO ct_op.
    ENDWHILE.

    CLEAR ls_op.
    ls_op-status = mc_status-delete.
    WHILE lv_i < lv_old_cnt.
      ls_op-old = iv_from + lv_i.
      APPEND ls_op TO ct_op.
      lv_i = lv_i + 1.
    ENDWHILE.

    CLEAR ls_op.
    ls_op-status = mc_status-insert.
    WHILE lv_j < lv_new_cnt.
      ls_op-new = iv_from + lv_j.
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
                             it_old    = it_old
                             it_new    = it_new
                   CHANGING  ct_diff   = ct_diff ).
      ELSEIF lv_old <> 0.
        _add_line( EXPORTING iv_status = mc_status-delete
                             iv_old    = lv_old
                             iv_new    = 0
                             it_old    = it_old
                             it_new    = it_new
                   CHANGING  ct_diff   = ct_diff ).
      ELSE.
        _add_line( EXPORTING iv_status = mc_status-insert
                             iv_old    = 0
                             iv_new    = lv_new
                             it_old    = it_old
                             it_new    = it_new
                   CHANGING  ct_diff   = ct_diff ).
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
    IF iv_old > 0.
      READ TABLE it_old INTO ls_line-old_value INDEX iv_old.
    ENDIF.
    IF iv_new > 0.
      READ TABLE it_new INTO ls_line-new_value INDEX iv_new.
    ENDIF.

    CASE iv_status.
      WHEN mc_status-change.
        ls_line-icon      = icon_change.
        ls_line-row_color = 'C300'.
      WHEN mc_status-insert.
        ls_line-icon      = icon_insert_row.
        ls_line-row_color = 'C500'.
      WHEN mc_status-delete.
        ls_line-icon      = icon_delete_row.
        ls_line-row_color = 'C600'.
    ENDCASE.

    APPEND ls_line TO ct_diff.
  ENDMETHOD.

  METHOD show.
    DATA lt_old  TYPE stringtab.
    DATA lt_new  TYPE stringtab.
    DATA lt_diff TYPE tt_line.

    lt_old  = to_lines( ir_old ).
    lt_new  = to_lines( ir_new ).
    lt_diff = compare( it_old = lt_old
                       it_new = lt_new ).

    DATA lo_viewer TYPE REF TO lcl_diff_viewer.
    CREATE OBJECT lo_viewer
      EXPORTING
        it_diff      = lt_diff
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
    mt_diff      = it_diff.
    mv_title     = iv_title.
    mv_old_title = iv_old_title.
    mv_new_title = iv_new_title.
  ENDMETHOD.

  METHOD _fill_table.
    GET REFERENCE OF mt_diff INTO mr_table.
  ENDMETHOD.

  METHOD _get_layout.
    DATA lv_changed  TYPE i.
    DATA lv_inserted TYPE i.
    DATA lv_deleted  TYPE i.
    DATA lv_text     TYPE string.
    DATA ls_diff     TYPE REF TO lcl_diff=>ts_line.

    rs_layout = super->_get_layout( ).
    rs_layout-info_fname = 'ROW_COLOR'.

    LOOP AT mt_diff REFERENCE INTO ls_diff.
      CASE ls_diff->status.
        WHEN lcl_diff=>mc_status-change.
          lv_changed = lv_changed + 1.
        WHEN lcl_diff=>mc_status-insert.
          lv_inserted = lv_inserted + 1.
        WHEN lcl_diff=>mc_status-delete.
          lv_deleted = lv_deleted + 1.
      ENDCASE.
    ENDLOOP.

    IF lv_changed = 0 AND lv_inserted = 0 AND lv_deleted = 0.
      rs_layout-grid_title = 'No differences'(d02).
      RETURN.
    ENDIF.

    DATA lv_num TYPE string.
    lv_num = lv_changed.
    CONCATENATE lv_num 'changed,'(d03) INTO lv_text SEPARATED BY space.
    lv_num = lv_inserted.
    CONCATENATE lv_text lv_num 'inserted,'(d04) INTO lv_text SEPARATED BY space.
    lv_num = lv_deleted.
    CONCATENATE lv_text lv_num 'deleted'(d05) INTO lv_text SEPARATED BY space.
    rs_layout-grid_title = lv_text.
  ENDMETHOD.

  METHOD _get_catalog.
    DATA lr_catalog TYPE REF TO lvc_s_fcat.

    add_fcat_field 'ICON' '---'.
    lr_catalog->outputlen = 3.                           "#EC NUMBER_OK

    add_fcat_field 'STATUS' ''.
    lr_catalog->tech = abap_true.

    add_fcat_field 'ROW_COLOR' ''.
    lr_catalog->tech = abap_true.

    add_fcat_field 'OLD_LINE' '#'.
    lr_catalog->no_zero   = abap_true.
    lr_catalog->outputlen = 4.                           "#EC NUMBER_OK

    add_fcat_field 'OLD_VALUE' mv_old_title.
    lr_catalog->outputlen = 60.                          "#EC NUMBER_OK

    add_fcat_field 'NEW_LINE' '#'.
    lr_catalog->no_zero   = abap_true.
    lr_catalog->outputlen = 4.                           "#EC NUMBER_OK

    add_fcat_field 'NEW_VALUE' mv_new_title.
    lr_catalog->outputlen = 60.                          "#EC NUMBER_OK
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
      ls_filter-fieldname = 'STATUS'.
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
