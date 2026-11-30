*&---------------------------------------------------------------------*
*& Compare option with the same option in another system (via RFC)
*&---------------------------------------------------------------------*

CLASS lcl_sys_compare DEFINITION INHERITING FROM lcl_tab FINAL FRIENDS zcl_eui_event_caller.
  PUBLIC SECTION.
    CLASS-METHODS:
      " Ask RFC destination, read remote option & show result
      start
        IMPORTING
                  is_db_key       TYPE ts_db_key
        RETURNING VALUE(rv_copied) TYPE abap_bool,

      " Ask RFC destination & compare 1 field: remote value <-> current value
      compare_field
        IMPORTING
          is_db_key    TYPE ts_db_key
          ir_fld_value TYPE REF TO lcl_editor=>ts_fld_value.

    METHODS:
      constructor
        IMPORTING
          it_remote     TYPE zcl_aqo_helper=>tt_field_value
          iv_remote_sys TYPE csequence.

    DATA:
      " Some remote values were copied to the current option
      mv_copied TYPE abap_bool READ-ONLY.

  PROTECTED SECTION.
    METHODS:
      _fill_table       REDEFINITION,
      _get_layout       REDEFINITION,
      _get_catalog      REDEFINITION,
      _get_status       REDEFINITION,
      _get_filter       REDEFINITION,
      _get_toolbar      REDEFINITION,
      _on_hotspot_click REDEFINITION,
      _on_user_command  REDEFINITION.

  PRIVATE SECTION.
    CONSTANTS:
      BEGIN OF mc_button,
        only_diff   TYPE syucomm VALUE '_ONLY_DIFF',
        take_remote TYPE syucomm VALUE '_TAKE_REMOTE',
      END OF mc_button,

      " Also sort order
      BEGIN OF mc_status,
        differ      TYPE char1 VALUE '1',
        error       TYPE char1 VALUE '2',
        declaration TYPE char1 VALUE '3',
        only_local  TYPE char1 VALUE '4',
        only_remote TYPE char1 VALUE '5',
        equal       TYPE char1 VALUE '9',
      END OF mc_status.

    TYPES:
      BEGIN OF ts_cmp,
        icon           TYPE icon_d,
        name           TYPE zcl_eui_type=>ts_field_desc-name,
        label          TYPE zcl_eui_type=>ts_field_desc-label,
        ui_type        TYPE zcl_eui_type=>ts_field_desc-ui_type,
        status         TYPE char1,
        status_text    TYPE char40,
        diff           TYPE icon_d,
        local_changed  TYPE sydatum,
        local_login    TYPE syuname,
        remote_changed TYPE sydatum,
        remote_login   TYPE syuname,
        row_color      TYPE char4,
      END OF ts_cmp,
      tt_cmp TYPE STANDARD TABLE OF ts_cmp WITH DEFAULT KEY,

      BEGIN OF ts_value,
        name         TYPE zcl_eui_type=>ts_field_desc-name,
        local_exist  TYPE abap_bool,
        remote_exist TYPE abap_bool,
        " Local declaration has priority
        field_desc   TYPE zcl_eui_type=>ts_field_desc,
        remote_desc  TYPE zcl_eui_type=>ts_field_desc,
        local_ref    TYPE REF TO data,
        remote_ref   TYPE REF TO data,
        remote_json  TYPE string,
        remote_date  TYPE sydatum,
        remote_login TYPE syuname,
        is_editable  TYPE zdaqo_edit_in_prod,
        error_text   TYPE string,
      END OF ts_value,
      tt_value TYPE HASHED TABLE OF ts_value WITH UNIQUE KEY name,

      " Option in remote system
      BEGIN OF ts_remote,
        ok      TYPE abap_bool,
        sys     TYPE string, " SID/client (destination)
        t_field TYPE zcl_aqo_helper=>tt_field_value,
      END OF ts_remote.

    CLASS-DATA:
      " Last used destination in current session
      mv_last_dest TYPE rfcdes-rfcdest.

    CLASS-METHODS:
      " Ask RFC destination & read the option in remote system
      _read_remote
        IMPORTING
                  is_db_key        TYPE ts_db_key
        RETURNING VALUE(rs_remote) TYPE ts_remote,

      " Last (current) value of the remote field
      _get_last_history
        IMPORTING
                  is_remote         TYPE zcl_aqo_helper=>ts_field_value
        RETURNING VALUE(rs_history) TYPE zcl_aqo_helper=>ts_history_value,

      " Side by side: remote (left) <-> current (right)
      _show_diff
        IMPORTING
          ir_remote     TYPE REF TO data
          ir_local      TYPE REF TO data
          is_field_desc TYPE zcl_eui_type=>ts_field_desc
          iv_remote_sys TYPE csequence.

    DATA:
      mt_cmp        TYPE tt_cmp,
      mt_value      TYPE tt_value,
      mv_remote_sys TYPE string,
      mv_only_diff  TYPE abap_bool VALUE abap_true.

    METHODS:
      _fill_values
        IMPORTING
          it_remote TYPE zcl_aqo_helper=>tt_field_value,

      _fill_cmp_row
        IMPORTING
          is_value TYPE ts_value
        CHANGING
          cs_cmp   TYPE ts_cmp,

      _is_same_declaration
        IMPORTING
                  is_value     TYPE ts_value
        RETURNING VALUE(rv_ok) TYPE abap_bool,

      _take_remote
        IMPORTING
          io_grid TYPE REF TO cl_gui_alv_grid,

      _set_filter
        IMPORTING
          io_grid TYPE REF TO cl_gui_alv_grid.
ENDCLASS.

*&---------------------------------------------------------------------*
*&---------------------------------------------------------------------*

CLASS lcl_sys_compare IMPLEMENTATION.
  METHOD start.
    DATA ls_remote TYPE ts_remote.

    ls_remote = _read_remote( is_db_key ).
    CHECK ls_remote-ok = abap_true.

    DATA lo_compare TYPE REF TO lcl_sys_compare.
    CREATE OBJECT lo_compare
      EXPORTING
        it_remote     = ls_remote-t_field
        iv_remote_sys = ls_remote-sys.
    lo_compare->show( ).

    rv_copied = lo_compare->mv_copied.
  ENDMETHOD.

  METHOD compare_field.
    DATA ls_remote  TYPE ts_remote.
    DATA lr_remote  TYPE REF TO zcl_aqo_helper=>ts_field_value.
    DATA ls_history TYPE zcl_aqo_helper=>ts_history_value.
    DATA lr_value   TYPE REF TO data.
    DATA lo_error   TYPE REF TO zcx_eui_exception.

    CHECK ir_fld_value IS NOT INITIAL.
    ls_remote = _read_remote( is_db_key ).
    CHECK ls_remote-ok = abap_true.

    " Not existing in remote system -> compare with empty value
    READ TABLE ls_remote-t_field REFERENCE INTO lr_remote
     WITH TABLE KEY name = ir_fld_value->name.
    IF sy-subrc = 0.
      ls_history = _get_last_history( lr_remote->* ).
    ELSE.
      MESSAGE 'Only in current system'(c07) TYPE 'S'.
    ENDIF.

    " Convert to current declaration
    TRY.
        lr_value = lcl_diff=>json_to_data( iv_json       = ls_history-h_value
                                           is_field_desc = ir_fld_value->field_desc ).
      CATCH zcx_eui_exception INTO lo_error.
        MESSAGE lo_error TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
    ENDTRY.

    _show_diff( ir_remote     = lr_value
                ir_local      = ir_fld_value->cur_value
                is_field_desc = ir_fld_value->field_desc
                iv_remote_sys = ls_remote-sys ).
  ENDMETHOD.

  METHOD _get_last_history.
    DATA lv_last TYPE i.
    lv_last = lines( is_remote-value ).
    READ TABLE is_remote-value INTO rs_history INDEX lv_last.
  ENDMETHOD.

  METHOD _show_diff.
    DATA lv_title     TYPE string.
    DATA lv_old_title TYPE string.

    CONCATENATE 'Compare'(h01) is_field_desc-label INTO lv_title SEPARATED BY space.
    CONCATENATE 'Remote'(c18) iv_remote_sys INTO lv_old_title SEPARATED BY space.

    lcl_diff=>show( ir_old        = ir_remote
                    ir_new        = ir_local
                    iv_title      = lv_title
                    iv_old_title  = lv_old_title
                    iv_new_title  = 'Current system'(c19)
                    is_field_desc = is_field_desc ).
  ENDMETHOD.

  METHOD _read_remote.
    DATA lv_dest        TYPE rfcdes-rfcdest.
    DATA lv_ok          TYPE abap_bool.
    DATA lv_fields      TYPE xstring.
    DATA lv_description TYPE zdaqo_short_text.
    DATA lv_sysid       TYPE sysysid.
    DATA lv_mandt       TYPE symandt.
    DATA lv_message     TYPE c LENGTH 255.
    DATA lo_error       TYPE REF TO cx_root.

    CHECK go_editor->mo_option IS NOT INITIAL
      AND is_db_key-package_id IS NOT INITIAL
      AND is_db_key-option_id  IS NOT INITIAL.

    " RFC destination of another system (SM59)
    lv_dest = mv_last_dest.
    zcl_eui_screen=>edit_in_popup(
     EXPORTING iv_label    = 'RFC destination'(c02)
               iv_editable = abap_true
     CHANGING  cv_ok       = lv_ok
               cv_value    = lv_dest ).
    CHECK lv_ok = abap_true AND lv_dest IS NOT INITIAL.
    mv_last_dest = lv_dest.

    CALL FUNCTION 'ZFM_AQO_READ_OPTION'
      DESTINATION lv_dest
      EXPORTING
        iv_package_id         = is_db_key-package_id
        iv_option_id          = is_db_key-option_id
      IMPORTING
        ev_fields             = lv_fields
        ev_description        = lv_description
        ev_sysid              = lv_sysid
        ev_mandt              = lv_mandt
      EXCEPTIONS
        not_found             = 1
        no_authority          = 2
        system_failure        = 3 MESSAGE lv_message
        communication_failure = 4 MESSAGE lv_message
        OTHERS                = 5.
    CASE sy-subrc.
      WHEN 0.
      WHEN 1.
        MESSAGE 'Option not found in remote system'(c12) TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
      WHEN 2.
        MESSAGE 'No authorization to read option in remote system'(c13) TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
      WHEN 3 OR 4.
        " Probably AQO (ZFM_AQO_READ_OPTION) is not installed in remote system
        MESSAGE lv_message TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
      WHEN OTHERS.
        MESSAGE ID sy-msgid TYPE 'S' NUMBER sy-msgno DISPLAY LIKE 'E'
         WITH sy-msgv1 sy-msgv2 sy-msgv3 sy-msgv4.
        RETURN.
    ENDCASE.

    " Same format as in ZCL_AQO_OPTION=>CREATE( )
    TRY.
        IF lv_fields IS NOT INITIAL.
          CALL TRANSFORMATION id
           SOURCE XML lv_fields
           RESULT field_opt = rs_remote-t_field.
        ENDIF.
      CATCH cx_root INTO lo_error.                       "#EC CATCH_ALL
        MESSAGE lo_error TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
    ENDTRY.

    CONCATENATE lv_sysid `/` lv_mandt ` (` lv_dest `)` INTO rs_remote-sys.
    rs_remote-ok = abap_true.
  ENDMETHOD.

  METHOD constructor.
    super->constructor( ).
    mv_remote_sys = iv_remote_sys.
    _fill_values( it_remote ).
  ENDMETHOD.

  METHOD _fill_values.
    DATA ls_value     TYPE ts_value.
    DATA lr_value     TYPE REF TO ts_value.
    DATA lr_fld_value TYPE REF TO lcl_editor=>ts_fld_value.
    DATA lr_remote    TYPE REF TO zcl_aqo_helper=>ts_field_value.
    DATA ls_history   TYPE zcl_aqo_helper=>ts_history_value.
    DATA lo_error     TYPE REF TO zcx_eui_exception.

    CLEAR mt_value.

    " Current values in editor (also not saved yet)
    LOOP AT go_editor->mt_fld_value REFERENCE INTO lr_fld_value.
      CLEAR ls_value.
      ls_value-name        = lr_fld_value->name.
      ls_value-local_exist = abap_true.
      ls_value-field_desc  = lr_fld_value->field_desc.
      ls_value-local_ref   = lr_fld_value->cur_value.
      ls_value-is_editable = lr_fld_value->is_editable.
      INSERT ls_value INTO TABLE mt_value.
    ENDLOOP.

    " Last values in remote system
    LOOP AT it_remote REFERENCE INTO lr_remote.
      READ TABLE mt_value REFERENCE INTO lr_value
       WITH TABLE KEY name = lr_remote->name.
      IF sy-subrc <> 0.
        CLEAR ls_value.
        ls_value-name       = lr_remote->name.
        ls_value-field_desc = lr_remote->field_desc.
        INSERT ls_value INTO TABLE mt_value REFERENCE INTO lr_value.
      ENDIF.

      lr_value->remote_exist = abap_true.
      lr_value->remote_desc  = lr_remote->field_desc.

      ls_history = _get_last_history( lr_remote->* ).
      lr_value->remote_json  = ls_history-h_value.
      lr_value->remote_date  = ls_history-changed.
      lr_value->remote_login = ls_history-login.

      " Convert to current declaration
      TRY.
          lr_value->remote_ref = lcl_diff=>json_to_data( iv_json       = lr_value->remote_json
                                                         is_field_desc = lr_value->field_desc ).
        CATCH zcx_eui_exception INTO lo_error.
          lr_value->error_text = lo_error->get_text( ).
      ENDTRY.
    ENDLOOP.

    " For not existing in remote system (Compare with empty value)
    LOOP AT mt_value REFERENCE INTO lr_value WHERE remote_exist <> abap_true. "#EC CI_HASHSEQ
      TRY.
          lr_value->remote_ref = lcl_diff=>json_to_data( iv_json       = ''
                                                         is_field_desc = lr_value->field_desc ).
        CATCH zcx_eui_exception INTO lo_error.
          lr_value->error_text = lo_error->get_text( ).
      ENDTRY.
    ENDLOOP.

    " For not existing in current system
    LOOP AT mt_value REFERENCE INTO lr_value WHERE local_exist <> abap_true. "#EC CI_HASHSEQ
      TRY.
          lr_value->local_ref = lcl_diff=>json_to_data( iv_json       = ''
                                                        is_field_desc = lr_value->field_desc ).
        CATCH zcx_eui_exception INTO lo_error.
          lr_value->error_text = lo_error->get_text( ).
      ENDTRY.
    ENDLOOP.
  ENDMETHOD.

  METHOD _fill_table.
    DATA ls_cmp       TYPE ts_cmp.
    DATA lr_value     TYPE REF TO ts_value.
    DATA lr_fld_value TYPE REF TO lcl_editor=>ts_fld_value.
    DATA ls_history   TYPE zcl_aqo_helper=>ts_history_value.

    CLEAR mt_cmp.
    LOOP AT mt_value REFERENCE INTO lr_value.             "#EC CI_HASHSEQ
      CLEAR ls_cmp.
      ls_cmp-name    = lr_value->name.
      ls_cmp-label   = lr_value->field_desc-label.
      ls_cmp-ui_type = lr_value->field_desc-ui_type.

      " Last saved change in current system
      READ TABLE go_editor->mt_fld_value REFERENCE INTO lr_fld_value
       WITH KEY name = lr_value->name.
      IF sy-subrc = 0.
        ls_history = _get_last_history( lr_fld_value->_field_value ).
        ls_cmp-local_changed = ls_history-changed.
        ls_cmp-local_login   = ls_history-login.
      ENDIF.

      _fill_cmp_row( EXPORTING is_value = lr_value->*
                     CHANGING  cs_cmp   = ls_cmp ).
      APPEND ls_cmp TO mt_cmp.
    ENDLOOP.

    SORT mt_cmp BY status name.
    GET REFERENCE OF mt_cmp INTO mr_table.
  ENDMETHOD.

  METHOD _fill_cmp_row.
    FIELD-SYMBOLS: <lv_local>  TYPE any,
                   <lv_remote> TYPE any.

    cs_cmp-diff = icon_compare.

    IF is_value-error_text IS NOT INITIAL.
      cs_cmp-status      = mc_status-error.
      cs_cmp-status_text = is_value-error_text.
    ELSEIF is_value-local_exist <> abap_true.
      cs_cmp-status      = mc_status-only_remote.
      cs_cmp-status_text = 'Only in remote system'(c08).
    ELSEIF is_value-remote_exist <> abap_true.
      cs_cmp-status      = mc_status-only_local.
      cs_cmp-status_text = 'Only in current system'(c07).
    ELSE.
      ASSIGN is_value-local_ref->*  TO <lv_local>.
      ASSIGN is_value-remote_ref->* TO <lv_remote>.

      IF <lv_local> <> <lv_remote>.
        cs_cmp-status      = mc_status-differ.
        cs_cmp-status_text = 'Values differ'(c05).
      ELSEIF _is_same_declaration( is_value ) <> abap_true.
        cs_cmp-status      = mc_status-declaration.
        cs_cmp-status_text = 'Equal values, declaration differs'(c06).
      ELSE.
        cs_cmp-status      = mc_status-equal.
        cs_cmp-status_text = 'Equal'(c04).
      ENDIF.
    ENDIF.

    CASE cs_cmp-status.
        " Values are the same (Only labels, types... of declaration may differ)
      WHEN mc_status-equal OR mc_status-declaration.
        cs_cmp-icon = icon_led_green.
      WHEN mc_status-differ.
        cs_cmp-icon      = icon_led_yellow.
        cs_cmp-row_color = 'C300'.
      WHEN mc_status-error.
        cs_cmp-icon      = icon_led_red.
        cs_cmp-row_color = 'C600'.
      WHEN OTHERS.
        cs_cmp-icon      = icon_led_inactive.
        cs_cmp-row_color = 'C200'.
    ENDCASE.

    " Who changed in remote system
    cs_cmp-remote_changed = is_value-remote_date.
    cs_cmp-remote_login   = is_value-remote_login.
  ENDMETHOD.

  METHOD _is_same_declaration.
    CHECK is_value-field_desc-ui_type   = is_value-remote_desc-ui_type
      AND is_value-field_desc-sys_type  = is_value-remote_desc-sys_type
      AND is_value-field_desc-length    = is_value-remote_desc-length
      AND is_value-field_desc-decimals  = is_value-remote_desc-decimals
      AND is_value-field_desc-sub_fdesc = is_value-remote_desc-sub_fdesc.
    rv_ok = abap_true.
  ENDMETHOD.

  METHOD _get_layout.
    rs_layout = super->_get_layout( ).
    rs_layout-sel_mode   = 'A'.
    rs_layout-info_fname = 'ROW_COLOR'.
    CONCATENATE 'Compare with'(c03) mv_remote_sys INTO rs_layout-grid_title SEPARATED BY space.

    READ TABLE mt_cmp TRANSPORTING NO FIELDS
     WITH KEY status = mc_status-equal.
    CHECK sy-subrc = 0 AND sy-tabix = 1.
    CONCATENATE rs_layout-grid_title ` - ` 'No differences'(d02) INTO rs_layout-grid_title.
  ENDMETHOD.

  METHOD _get_status.
    DATA lv_title TYPE string.
    lv_title = go_editor->get_title( iv_add_opt_info = abap_true ).
    CONCATENATE lv_title ` <-> ` mv_remote_sys INTO rs_status-title.
  ENDMETHOD.

  METHOD _get_catalog.
    DATA lr_catalog TYPE REF TO lvc_s_fcat.

    add_fcat_field 'ICON' '---'.
    lr_catalog->outputlen = 3.                           "#EC NUMBER_OK

    add_fcat_field 'NAME' ''.
    lr_catalog->outputlen = 15.                          "#EC NUMBER_OK

    add_fcat_field 'LABEL' ''.
    lr_catalog->outputlen = 24.                          "#EC NUMBER_OK

    add_fcat_field 'UI_TYPE' 'Kind'(knd).
    lr_catalog->outputlen = 8.                           "#EC NUMBER_OK

    add_fcat_field 'STATUS' ''.
    lr_catalog->tech = abap_true.

    add_fcat_field 'STATUS_TEXT' 'Result'(c09).
    lr_catalog->outputlen = 30.                          "#EC NUMBER_OK

    add_fcat_field 'DIFF' 'Compare'(h01).
    lr_catalog->hotspot   = abap_true.
    lr_catalog->outputlen = 8.                           "#EC NUMBER_OK

    add_fcat_field 'LOCAL_CHANGED' 'Changed (current)'(c10).
    add_fcat_field 'LOCAL_LOGIN'   'User (current)'(c11).

    add_fcat_field 'REMOTE_CHANGED' 'Changed (remote)'(c14).
    add_fcat_field 'REMOTE_LOGIN'   'User (remote)'(c15).

    add_fcat_field 'ROW_COLOR' ''.
    lr_catalog->tech = abap_true.
  ENDMETHOD.

  METHOD _get_filter.
    FIELD-SYMBOLS <ls_filter> LIKE LINE OF rt_filter.
    CHECK mv_only_diff = abap_true.

    APPEND INITIAL LINE TO rt_filter ASSIGNING <ls_filter>.
    <ls_filter>-fieldname = 'STATUS'.
    <ls_filter>-sign      = 'E'.
    <ls_filter>-option    = 'EQ'.
    <ls_filter>-low       = mc_status-equal.
  ENDMETHOD.

  METHOD _get_toolbar.
    FIELD-SYMBOLS <ls_button> LIKE LINE OF rt_toolbar.

    _add_toggle_button( EXPORTING iv_function = mc_button-only_diff
                                  iv_text     = 'Only differences'(d01)
                                  iv_on       = mv_only_diff
                        CHANGING  ct_toolbar  = rt_toolbar ).

    APPEND INITIAL LINE TO rt_toolbar ASSIGNING <ls_button>.
    <ls_button>-butn_type = cntb_btype_sep.

    APPEND INITIAL LINE TO rt_toolbar ASSIGNING <ls_button>.
    <ls_button>-function  = mc_button-take_remote.
    <ls_button>-icon      = icon_import.
    <ls_button>-text      = 'Take remote value'(c16).
    <ls_button>-quickinfo = 'Copy remote value of selected fields to current option'(c17).
    IF go_editor->mv_read_only = abap_true.
      <ls_button>-disabled = abap_true.
    ENDIF.
  ENDMETHOD.

  METHOD _on_hotspot_click.
    DATA lr_cmp   TYPE REF TO ts_cmp.
    DATA lr_value TYPE REF TO ts_value.

    CHECK e_column_id-fieldname = 'DIFF'.
    READ TABLE mt_cmp REFERENCE INTO lr_cmp INDEX e_row_id-index.
    CHECK sy-subrc = 0.

    READ TABLE mt_value REFERENCE INTO lr_value
     WITH TABLE KEY name = lr_cmp->name.
    CHECK sy-subrc = 0
      AND lr_value->local_ref  IS NOT INITIAL
      AND lr_value->remote_ref IS NOT INITIAL.

    _show_diff( ir_remote     = lr_value->remote_ref
                ir_local      = lr_value->local_ref
                is_field_desc = lr_value->field_desc
                iv_remote_sys = mv_remote_sys ).
  ENDMETHOD.

  METHOD _on_user_command.
    CASE e_ucomm.
      WHEN mc_button-only_diff.
        IF mv_only_diff = abap_true.
          mv_only_diff = abap_false.
        ELSE.
          mv_only_diff = abap_true.
        ENDIF.
        _set_filter( sender ).

      WHEN mc_button-take_remote.
        _take_remote( sender ).
    ENDCASE.
  ENDMETHOD.

  METHOD _set_filter.
    DATA lt_filter TYPE lvc_t_filt.
    lt_filter = _get_filter( ).
    io_grid->set_filter_criteria( lt_filter ).
    io_grid->refresh_table_display( ).
    io_grid->set_toolbar_interactive( ).
  ENDMETHOD.

  METHOD _take_remote.
    DATA lt_row   TYPE lvc_t_row.
    DATA ls_row   TYPE lvc_s_row.
    DATA lr_cmp   TYPE REF TO ts_cmp.
    DATA lr_value TYPE REF TO ts_value.
    DATA lv_count TYPE i.
    DATA lv_skip  TYPE i.
    FIELD-SYMBOLS: <lv_local>  TYPE any,
                   <lv_remote> TYPE any.

    io_grid->get_selected_rows( IMPORTING et_index_rows = lt_row ).
    DELETE lt_row WHERE rowtype IS NOT INITIAL.
    IF lt_row IS INITIAL.
      MESSAGE 'Select rows (fields) first'(c20) TYPE 'S' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.

    CHECK zcl_eui_screen=>confirm(
            iv_title    = 'Take remote value'(c16)
            iv_question = 'Replace current values of selected fields with remote values?'(c21)
            iv_icon_1   = 'ICON_IMPORT' ) = abap_true.

    LOOP AT lt_row INTO ls_row.
      READ TABLE mt_cmp REFERENCE INTO lr_cmp INDEX ls_row-index.
      CHECK sy-subrc = 0.

      READ TABLE mt_value REFERENCE INTO lr_value
       WITH TABLE KEY name = lr_cmp->name.
      CHECK sy-subrc = 0.

      " Only for fields which exist in both systems & differ
      IF lr_value->local_exist  <> abap_true OR
         lr_value->remote_exist <> abap_true OR
         lr_value->error_text   IS NOT INITIAL OR
         go_editor->is_editable( lr_value->is_editable ) <> abap_true.
        lv_skip = lv_skip + 1.
        CONTINUE.
      ENDIF.
      CHECK lr_cmp->status = mc_status-differ.

      ASSIGN lr_value->local_ref->*  TO <lv_local>.
      ASSIGN lr_value->remote_ref->* TO <lv_remote>.
      <lv_local> = <lv_remote>.
      lv_count = lv_count + 1.
    ENDLOOP.

    IF lv_count > 0.
      mv_copied = abap_true.
      _fill_table( ).
      io_grid->refresh_table_display( ).
    ENDIF.

    DATA lv_text TYPE string.
    DATA lv_num  TYPE string.
    lv_num = lv_count.
    CONCATENATE 'Fields copied:'(c22) lv_num INTO lv_text SEPARATED BY space.
    IF lv_skip > 0.
      lv_num = lv_skip.
      CONCATENATE lv_text ',' INTO lv_text.
      CONCATENATE lv_text 'skipped:'(c23) lv_num INTO lv_text SEPARATED BY space.
    ENDIF.
    MESSAGE lv_text TYPE 'S'.
  ENDMETHOD.
ENDCLASS.
