*&---------------------------------------------------------------------*
*&---------------------------------------------------------------------*

CLASS lcl_history_logs DEFINITION INHERITING FROM lcl_tab FINAL FRIENDS zcl_eui_event_caller.
  PUBLIC SECTION.
    METHODS:
      constructor
       IMPORTING
         ir_fld_value TYPE REF TO lcl_editor=>ts_fld_value.

    DATA:
      " Current value was replaced by an old version
      mv_restored TYPE abap_bool READ-ONLY.

  PROTECTED SECTION.
    DATA:
      mr_fld_copy  TYPE REF TO lcl_editor=>ts_fld_value,
      " Original field (for restoring)
      mr_fld_value TYPE REF TO lcl_editor=>ts_fld_value.

    METHODS:
      _fill_table       REDEFINITION,
      _get_layout       REDEFINITION,
      _get_status       REDEFINITION,
      _get_catalog      REDEFINITION,
      _get_toolbar      REDEFINITION,
      _on_hotspot_click REDEFINITION,
      _on_user_command  REDEFINITION.

  PRIVATE SECTION.
    CONSTANTS:
      BEGIN OF mc_button,
        compare     TYPE syucomm VALUE '_COMPARE',
        sys_compare TYPE syucomm VALUE '_SYS_COMPARE',
        restore     TYPE syucomm VALUE '_RESTORE',
      END OF mc_button.

    METHODS:
      _get_selected_rows
        IMPORTING
                  io_grid         TYPE REF TO cl_gui_alv_grid
        RETURNING VALUE(rt_index) TYPE int4_table,

      _get_version_title
        IMPORTING
                  is_row          TYPE any
        RETURNING VALUE(rv_title) TYPE string,

      _compare
        IMPORTING
          it_index TYPE int4_table,

      _restore
        IMPORTING
          it_index TYPE int4_table.
ENDCLASS.


CLASS lcl_history_logs IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    mr_fld_value = ir_fld_value.

    CREATE DATA mr_fld_copy.
    mr_fld_copy->* = ir_fld_value->*.
    mr_fld_copy->is_editable = abap_undefined.
  ENDMETHOD.

  METHOD _fill_table.
    DATA ls_history_value TYPE zcl_aqo_helper=>ts_history_value.
    DATA lt_field_desc    TYPE zcl_eui_type=>tt_field_desc.
    DATA ls_field_desc    LIKE LINE OF lt_field_desc.
    DATA ls_field_desc_ui LIKE LINE OF lt_field_desc.
    DATA lv_name_txt      TYPE ad_namtext.
    TRY.
                                                            " 1-st
        ls_field_desc = zcl_eui_type=>get_field_desc(
           iv_data       = ls_history_value-changed
           iv_field_name = 'CHANGED' ).
        INSERT ls_field_desc INTO TABLE lt_field_desc.

                                                            " 2-nd
        ls_field_desc = zcl_eui_type=>get_field_desc(
           iv_data       = ls_history_value-login
           iv_field_name = 'LOGIN' ).
        INSERT ls_field_desc INTO TABLE lt_field_desc.

        " Full name of the user (the login alone says little)
        ls_field_desc = zcl_eui_type=>get_field_desc(
           iv_data       = lv_name_txt
           iv_field_name = 'NAME_TXT' ).
        INSERT ls_field_desc INTO TABLE lt_field_desc.

                                                            " 3-rd
        ls_field_desc = mr_fld_copy->field_desc.
        ls_field_desc-name = '_VALUE'.
        INSERT ls_field_desc INTO TABLE lt_field_desc.

                                                            " 4-th
        IF ls_field_desc-ui_type <> zcl_eui_type=>mc_ui_type-range AND
           ls_field_desc-ui_type <> zcl_eui_type=>mc_ui_type-table.
          CLEAR ls_field_desc.
        ELSE.
          ls_field_desc_ui = zcl_eui_type=>get_field_desc(
             iv_data       = ls_history_value-h_value
             iv_field_name = '_VALUE_UI' ).
          INSERT ls_field_desc_ui INTO TABLE lt_field_desc.
        ENDIF.

        " Create structure
        FIELD-SYMBOLS: <ls_item> TYPE any.

        DATA: lo_struc TYPE REF TO cl_abap_structdescr,
              lr_type  TYPE REF TO data,
              lo_error TYPE REF TO zcx_eui_exception.
        lo_struc = zcl_eui_type=>create_structure( it_field_desc = lt_field_desc ).
        CREATE DATA lr_type TYPE HANDLE lo_struc.
        ASSIGN lr_type->* TO <ls_item>.
      CATCH zcx_eui_exception INTO lo_error.
        MESSAGE lo_error TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
    ENDTRY.

    " Main table
    FIELD-SYMBOLS <lt_hist_table> TYPE STANDARD TABLE.
    CREATE DATA mr_table LIKE STANDARD TABLE OF <ls_item>.
    ASSIGN mr_table->* TO <lt_hist_table>.

    " Full names of the users (read once per login)
    TYPES: BEGIN OF ts_user_name,
             bname      TYPE xubname,
             name_textc TYPE ad_namtext,
           END OF ts_user_name.
    DATA lt_user_name TYPE HASHED TABLE OF ts_user_name WITH UNIQUE KEY bname.
    DATA ls_user_name TYPE ts_user_name.
    FIELD-SYMBOLS <lv_name_txt> TYPE any.

    " Fill table
    DATA lr_history_value TYPE REF TO zcl_aqo_helper=>ts_history_value.
    LOOP AT mr_fld_copy->value REFERENCE INTO lr_history_value.
      CLEAR <ls_item>.
      MOVE-CORRESPONDING lr_history_value->* TO <ls_item>.

      READ TABLE lt_user_name INTO ls_user_name WITH TABLE KEY bname = lr_history_value->login.
      IF sy-subrc <> 0.
        CLEAR ls_user_name.
        ls_user_name-bname = lr_history_value->login.
        " The login could be deleted afterwards -> empty name (USER_ADDR is not filled in S/4)
        SELECT SINGLE p~name_text INTO ls_user_name-name_textc
        FROM usr21 AS u INNER JOIN adrp AS p ON p~persnumber = u~persnumber
        WHERE u~bname  = ls_user_name-bname
          AND p~nation = space.                           "#EC WARNOK
        INSERT ls_user_name INTO TABLE lt_user_name.
      ENDIF.
      ASSIGN COMPONENT 'NAME_TXT' OF STRUCTURE <ls_item> TO <lv_name_txt>.
      IF sy-subrc = 0.
        <lv_name_txt> = ls_user_name-name_textc.
      ENDIF.

      " From json
      FIELD-SYMBOLS <lv_value> TYPE any.
      ASSIGN COMPONENT '_VALUE' OF STRUCTURE <ls_item> TO <lv_value>.
      zcl_eui_conv=>from_json(
       EXPORTING
        iv_json = lr_history_value->h_value
        iv_mode = zcl_eui_conv=>mc_json_mode-safe
       IMPORTING
        ex_data = <lv_value> ).

      " Newest on the top
      INSERT <ls_item> INTO <lt_hist_table> INDEX 1.
    ENDLOOP.

    " Table or range
    IF ls_field_desc IS NOT INITIAL.
      zcl_eui_alv=>update_complex_fields(
       ir_table     = mr_table
       is_sub_field = ls_field_desc ).
    ENDIF.
  ENDMETHOD.

  METHOD _get_layout.
    rs_layout = super->_get_layout( ).
    rs_layout-sel_mode = 'A'.
    CONCATENATE 'View logs of'(vlo) mr_fld_copy->name INTO rs_layout-grid_title SEPARATED BY space.
  ENDMETHOD.

  METHOD _get_status.
    CONCATENATE 'Field'(fld) mr_fld_copy->label INTO rs_status-title SEPARATED BY space.
  ENDMETHOD.

  METHOD _get_catalog.
    DATA ls_fieldcat TYPE REF TO lvc_s_fcat.
    APPEND INITIAL LINE TO rt_catalog REFERENCE INTO ls_fieldcat.
    ls_fieldcat->fieldname = 'LOGIN'.
    ls_fieldcat->coltext   = 'Login'(lgn).

    APPEND INITIAL LINE TO rt_catalog REFERENCE INTO ls_fieldcat.
    ls_fieldcat->fieldname = 'NAME_TXT'.
    ls_fieldcat->outputlen = 25.

    APPEND INITIAL LINE TO rt_catalog REFERENCE INTO ls_fieldcat.
    ls_fieldcat->fieldname = '_VALUE_UI'.
    ls_fieldcat->hotspot   = abap_true.
  ENDMETHOD.

  METHOD _on_hotspot_click.
    FIELD-SYMBOLS:
      <lt_hist_table> TYPE STANDARD TABLE,
      <ls_hist_table> TYPE any,
      <mv_value>      TYPE any.

    ASSIGN mr_table->* TO <lt_hist_table>.
    CHECK sy-subrc = 0.

    " Current item
    READ TABLE <lt_hist_table> ASSIGNING <ls_hist_table> INDEX e_row_id-index.
    CHECK sy-subrc = 0.

    " Get reafarence to data (mr_fld_copy is copy to data)
    ASSIGN COMPONENT '_VALUE' OF STRUCTURE <ls_hist_table> TO <mv_value>.
    GET REFERENCE OF <mv_value> INTO mr_fld_copy->cur_value.

    " Table or range of the version (read only, is_editable = abap_undefined)
    go_editor->show_value( mr_fld_copy ).
  ENDMETHOD.
  METHOD _get_toolbar.
    FIELD-SYMBOLS <ls_button> LIKE LINE OF rt_toolbar.

    APPEND INITIAL LINE TO rt_toolbar ASSIGNING <ls_button>.
    <ls_button>-function  = mc_button-compare.
    <ls_button>-icon      = icon_compare.
    <ls_button>-text      = 'Compare'(h01).
    <ls_button>-quickinfo = 'Select 2 versions to compare'(h02).

    APPEND INITIAL LINE TO rt_toolbar ASSIGNING <ls_button>.
    <ls_button>-function  = mc_button-sys_compare.
    <ls_button>-icon      = icon_compare.
    <ls_button>-text      = 'Compare with system'(c01).
    <ls_button>-quickinfo = 'Compare current value with the same field in another system via RFC'(h10).

    APPEND INITIAL LINE TO rt_toolbar ASSIGNING <ls_button>.
    <ls_button>-function  = mc_button-restore.
    <ls_button>-icon      = icon_system_undo.
    <ls_button>-text      = <ls_button>-quickinfo = 'Restore version'(h03).
    IF go_editor->is_editable( mr_fld_value->is_editable ) <> abap_true.
      <ls_button>-disabled = abap_true.
    ENDIF.
  ENDMETHOD.

  METHOD _on_user_command.
    DATA lt_index TYPE int4_table.
    lt_index = _get_selected_rows( sender ).

    CASE e_ucomm.
      WHEN mc_button-compare.
        _compare( lt_index ).

      WHEN mc_button-sys_compare.
        DATA ls_db_key TYPE ts_db_key.
        MOVE-CORRESPONDING zsaqo3_general_info TO ls_db_key.
        lcl_sys_compare=>compare_field( is_db_key    = ls_db_key
                                        ir_fld_value = mr_fld_value ).

      WHEN mc_button-restore.
        _restore( lt_index ).
    ENDCASE.
  ENDMETHOD.

  METHOD _get_selected_rows.
    DATA lt_row   TYPE lvc_t_row.
    DATA ls_row   TYPE lvc_s_row.
    DATA lv_index TYPE i.

    io_grid->get_selected_rows( IMPORTING et_index_rows = lt_row ).
    LOOP AT lt_row INTO ls_row WHERE rowtype IS INITIAL.
      APPEND ls_row-index TO rt_index.
    ENDLOOP.

    " Current cell instead of selection
    IF rt_index IS INITIAL.
      io_grid->get_current_cell( IMPORTING e_row = lv_index ).
      IF lv_index > 0.
        APPEND lv_index TO rt_index.
      ENDIF.
    ENDIF.

    SORT rt_index.
  ENDMETHOD.

  METHOD _get_version_title.
    FIELD-SYMBOLS: <lv_changed> TYPE any,
                   <lv_login>   TYPE any.
    DATA lv_date TYPE char10.

    ASSIGN COMPONENT 'CHANGED' OF STRUCTURE is_row TO <lv_changed>.
    ASSIGN COMPONENT 'LOGIN'   OF STRUCTURE is_row TO <lv_login>.
    CHECK <lv_changed> IS ASSIGNED AND <lv_login> IS ASSIGNED.

    WRITE <lv_changed> TO lv_date.
    CONCATENATE lv_date <lv_login> INTO rv_title SEPARATED BY space.
  ENDMETHOD.

  METHOD _compare.
    DATA lv_index     TYPE i.
    DATA lr_old       TYPE REF TO data.
    DATA lr_new       TYPE REF TO data.
    DATA lv_old_title TYPE string.
    DATA lv_new_title TYPE string.
    DATA lv_title     TYPE string.
    FIELD-SYMBOLS: <lt_hist_table> TYPE STANDARD TABLE,
                   <ls_hist_row>   TYPE any,
                   <lv_value>      TYPE any.

    ASSIGN mr_table->* TO <lt_hist_table>.
    CHECK sy-subrc = 0.

    " Exactly 2 versions (current value -> 'Compare with system' with NONE)
    IF lines( it_index ) <> 2.
      MESSAGE 'Select exactly 2 rows'(h04) TYPE 'S' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.

    " Newest on the top -> the second one is older
    READ TABLE it_index INTO lv_index INDEX 2.
    READ TABLE <lt_hist_table> ASSIGNING <ls_hist_row> INDEX lv_index.
    CHECK sy-subrc = 0.
    ASSIGN COMPONENT '_VALUE' OF STRUCTURE <ls_hist_row> TO <lv_value>.
    GET REFERENCE OF <lv_value> INTO lr_old.
    lv_old_title = _get_version_title( <ls_hist_row> ).

    READ TABLE it_index INTO lv_index INDEX 1.
    READ TABLE <lt_hist_table> ASSIGNING <ls_hist_row> INDEX lv_index.
    CHECK sy-subrc = 0.
    ASSIGN COMPONENT '_VALUE' OF STRUCTURE <ls_hist_row> TO <lv_value>.
    GET REFERENCE OF <lv_value> INTO lr_new.
    lv_new_title = _get_version_title( <ls_hist_row> ).

    CONCATENATE 'Compare'(h01) mr_fld_value->label INTO lv_title SEPARATED BY space.
    lcl_diff=>show( ir_old        = lr_old
                    ir_new        = lr_new
                    iv_title      = lv_title
                    iv_old_title  = lv_old_title
                    iv_new_title  = lv_new_title
                    is_field_desc = mr_fld_value->field_desc ).
  ENDMETHOD.

  METHOD _restore.
    DATA lv_index TYPE i.
    DATA lv_text  TYPE string.
    FIELD-SYMBOLS: <lt_hist_table> TYPE STANDARD TABLE,
                   <ls_hist_row>   TYPE any,
                   <lv_old_value>  TYPE any,
                   <lv_cur_value>  TYPE any.

    IF go_editor->is_editable( mr_fld_value->is_editable ) <> abap_true.
      MESSAGE 'The field is not editable'(h08) TYPE 'S' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.

    IF lines( it_index ) <> 1.
      MESSAGE 'Select exactly 1 row'(h06) TYPE 'S' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.

    ASSIGN mr_table->* TO <lt_hist_table>.
    CHECK sy-subrc = 0.

    READ TABLE it_index INTO lv_index INDEX 1.
    READ TABLE <lt_hist_table> ASSIGNING <ls_hist_row> INDEX lv_index.
    CHECK sy-subrc = 0.

    ASSIGN COMPONENT '_VALUE' OF STRUCTURE <ls_hist_row> TO <lv_old_value>.
    CHECK sy-subrc = 0.

    ASSIGN mr_fld_value->cur_value->* TO <lv_cur_value>.
    CHECK sy-subrc = 0.

    IF <lv_cur_value> = <lv_old_value>.
      MESSAGE 'No differences'(d02) TYPE 'S'.
      RETURN.
    ENDIF.

    lv_text = _get_version_title( <ls_hist_row> ).
    CONCATENATE 'Replace current value with version'(h07) lv_text '?' INTO lv_text SEPARATED BY space.
    CHECK zcl_eui_screen=>confirm(
            iv_title    = 'Restore version'(h03)
            iv_question = lv_text
            iv_icon_1   = 'ICON_SYSTEM_UNDO' ) = abap_true.

    <lv_cur_value> = <lv_old_value>.
    mv_restored    = abap_true.

    MESSAGE 'Value restored. Save the option to apply it'(h09) TYPE 'S'.
  ENDMETHOD.
ENDCLASS.
