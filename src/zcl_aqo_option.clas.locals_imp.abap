*"* use this source file for the definition and implementation of
*"* local helper classes, interface definitions and type
*"* declarations

CLASS lcl_helper IMPLEMENTATION.
  METHOD create.
    CREATE OBJECT eo_opt.
    CLEAR: es_last_call,
           ev_use_cache,
           ev_cached.

    DATA lt_callstack TYPE abap_callstack.
    " Where-Used List
    CALL FUNCTION 'SYSTEM_CALLSTACK'
      EXPORTING
        max_level = 4
      IMPORTING
        callstack = lt_callstack.
    LOOP AT lt_callstack INTO es_last_call FROM 3 WHERE mainprogram <> 'ZCL_AQO_OPTION================CP'.
      EXIT.
    ENDLOOP.

    " Use package of calling include?
    IF sy-subrc = 0 AND cs_db_key-package_id IS INITIAL AND es_last_call-mainprogram <> zcl_aqo_helper=>mc_prog-editor.
      cs_db_key-package_id = get_default_package(
        is_stack    = es_last_call
        iv_is_class = iv_is_class ).
    ENDIF.

    " Only for programs: an editor (SAP GUI, web) always reads the database
    IF es_last_call-mainprogram <> zcl_aqo_helper=>mc_prog-editor AND zcl_aqo_helper=>is_in_editor( ) <> abap_true.
      ev_use_cache = abap_true.
      ev_cached    = cache_read( is_db_key = cs_db_key
                                 io_opt    = eo_opt ).
      CHECK ev_cached <> abap_true.
    ENDIF.

    " Load data
    zcl_aqo_helper=>get_by_key( EXPORTING is_db_key  = cs_db_key
                                CHANGING  cs_db_item = eo_opt->ms_db_item ).
  ENDMETHOD.

  METHOD is_gui_available.
    IF mv_gui = abap_undefined.
      mv_gui = abap_false.
      IF sy-batch <> abap_true.
        CALL FUNCTION 'GUI_IS_AVAILABLE'
          IMPORTING
            return = mv_gui.
      ENDIF.
    ENDIF.
    rv_ok = mv_gui.
  ENDMETHOD.

  METHOD cache_read.
    FIELD-SYMBOLS <ls_cache> LIKE LINE OF mt_cache.
    READ TABLE mt_cache ASSIGNING <ls_cache>
     WITH TABLE KEY package_id = is_db_key-package_id
                    option_id  = is_db_key-option_id.
    CHECK sy-subrc = 0.

    io_opt->ms_db_item     = <ls_cache>-db_item.
    io_opt->mt_field_value = <ls_cache>-field_value.
    rv_ok = abap_true.
  ENDMETHOD.

  METHOD cache_write.
    DATA ls_cache LIKE LINE OF mt_cache.
    ls_cache-package_id  = io_opt->ms_db_item-package_id.
    ls_cache-option_id   = io_opt->ms_db_item-option_id.
    ls_cache-db_item     = io_opt->ms_db_item.
    ls_cache-field_value = io_opt->mt_field_value.

    " Copy of the values of the declaration
    ls_cache-decl = get_decl_name( ir_data = ir_data
                                   io_data = io_data ).
    DATA ls_field_value TYPE REF TO zcl_aqo_helper=>ts_field_value.
    DATA lr_from        TYPE REF TO data.
    DATA ls_value       LIKE LINE OF ls_cache-value.
    FIELD-SYMBOLS <lv_from> TYPE any.
    FIELD-SYMBOLS <lv_to>   TYPE any.
    LOOP AT io_opt->mt_field_value REFERENCE INTO ls_field_value.
      CHECK ls_cache-decl IS NOT INITIAL.
      lr_from = io_opt->_get_abap_value( ir_data = ir_data
                                         io_data = io_data
                                         iv_name = ls_field_value->name ).
      IF lr_from IS INITIAL.
        CLEAR: ls_cache-decl,
               ls_cache-value.
        EXIT.
      ENDIF.

      ASSIGN lr_from->* TO <lv_from>.
      ls_value-name = ls_field_value->name.
      CREATE DATA ls_value-value LIKE <lv_from>.
      ASSIGN ls_value-value->* TO <lv_to>.
      <lv_to> = <lv_from>.
      APPEND ls_value TO ls_cache-value.
    ENDLOOP.

    FIELD-SYMBOLS <ls_cache> LIKE LINE OF mt_cache.
    READ TABLE mt_cache ASSIGNING <ls_cache>
     WITH TABLE KEY package_id = ls_cache-package_id
                    option_id  = ls_cache-option_id.
    IF sy-subrc = 0.
      IF iv_keep_value = abap_true.
        ls_cache-decl  = <ls_cache>-decl.
        ls_cache-value = <ls_cache>-value.
      ENDIF.
      MODIFY TABLE mt_cache FROM ls_cache.
      RETURN.
    ENDIF.

    INSERT ls_cache INTO TABLE mt_cache.
  ENDMETHOD.

  METHOD cache_refresh.
    READ TABLE mt_cache TRANSPORTING NO FIELDS
     WITH TABLE KEY package_id = io_opt->ms_db_item-package_id
                    option_id  = io_opt->ms_db_item-option_id.
    CHECK sy-subrc = 0.
    cache_write( io_opt        = io_opt
                 iv_keep_value = iv_keep_value ).
  ENDMETHOD.

  METHOD cache_read_values.
    FIELD-SYMBOLS <ls_cache> LIKE LINE OF mt_cache.
    READ TABLE mt_cache ASSIGNING <ls_cache>
     WITH TABLE KEY package_id = io_opt->ms_db_item-package_id
                    option_id  = io_opt->ms_db_item-option_id.
    CHECK sy-subrc = 0 AND <ls_cache>-decl IS NOT INITIAL.
    CHECK <ls_cache>-decl = get_decl_name( ir_data = ir_data
                                           io_data = io_data ).

    DATA ls_value TYPE REF TO ts_value.
    DATA lr_to    TYPE REF TO data.
    FIELD-SYMBOLS <lv_from> TYPE any.
    FIELD-SYMBOLS <lv_to>   TYPE any.
    LOOP AT <ls_cache>-value REFERENCE INTO ls_value.
      lr_to = io_opt->_get_abap_value( ir_data = ir_data
                                       io_data = io_data
                                       iv_name = ls_value->name ).
      IF lr_to IS INITIAL.
        RETURN.
      ENDIF.

      ASSIGN: lr_to->*           TO <lv_to>,
              ls_value->value->* TO <lv_from>.
      <lv_to> = <lv_from>.
    ENDLOOP.
    rv_ok = abap_true.
  ENDMETHOD.

  METHOD get_decl_name.
    DATA lo_type TYPE REF TO cl_abap_typedescr.
    IF io_data IS BOUND.
      lo_type = cl_abap_typedescr=>describe_by_object_ref( io_data ).
    ELSEIF ir_data IS BOUND.
      lo_type = cl_abap_typedescr=>describe_by_data_ref( ir_data ).
    ELSE.
      RETURN.
    ENDIF.
    rv_name = lo_type->absolute_name.
  ENDMETHOD.

  METHOD check_one_decl.
    FIELD-SYMBOLS <ls_cache> LIKE LINE OF mt_cache.
    READ TABLE mt_cache ASSIGNING <ls_cache>
     WITH TABLE KEY package_id = io_opt->ms_db_item-package_id
                    option_id  = io_opt->ms_db_item-option_id.
    CHECK sy-subrc = 0 AND <ls_cache>-decl IS NOT INITIAL AND <ls_cache>-decl NP '\TYPE=%_*'.

    DATA lv_decl TYPE string.
    lv_decl = get_decl_name( ir_data = ir_data
                             io_data = io_data ).
    CHECK lv_decl IS NOT INITIAL AND lv_decl NP '\TYPE=%_*' AND lv_decl <> <ls_cache>-decl.
    CHECK zcl_aqo_helper=>is_dev_mandt( ) = abap_true.

    DATA lv_message TYPE string.
    CONCATENATE 'Option'(od1) io_opt->ms_db_item-package_id '-' io_opt->ms_db_item-option_id
                'is declared twice in one session:'(od2) <ls_cache>-decl 'and'(od3) lv_decl
           INTO lv_message SEPARATED BY space.
    zcx_aqo_exception=>raise_sys_error( iv_message = lv_message ).
  ENDMETHOD.

  METHOD cache_delete.
    DELETE TABLE mt_cache WITH TABLE KEY package_id = io_opt->ms_db_item-package_id
                                         option_id  = io_opt->ms_db_item-option_id.
  ENDMETHOD.

  METHOD get_default_package.
    DATA lv_object   TYPE tadir-object.
    DATA lv_obj_name TYPE tadir-obj_name.

    IF iv_is_class = abap_true.
      SPLIT is_stack-mainprogram(30) AT '=' INTO lv_obj_name lv_object.
      lv_object   = 'CLAS'.
    ELSE.
      lv_obj_name = is_stack-mainprogram.
      lv_object   = 'PROG'.
    ENDIF.

    SELECT SINGLE devclass INTO rv_package
    FROM tadir
    WHERE pgmid    = 'R3TR'
      AND object   = lv_object
      AND obj_name = lv_obj_name.

    CHECK sy-subrc <> 0.
    zcx_aqo_exception=>raise_sys_error( iv_message = 'Cannot detect default package'(cdd) ).
  ENDMETHOD.

  METHOD check_package_exist.
    " Check for new packages
    DATA lv_devclass TYPE tdevc-devclass.
    SELECT SINGLE devclass INTO lv_devclass
    FROM tdevc
    WHERE devclass = iv_package_id.

    " Oops
    IF lv_devclass IS INITIAL.
      MESSAGE s020(zaqo_message) WITH iv_package_id INTO sy-msgli.
      zcx_aqo_exception=>raise_sys_error( ).
    ENDIF.
  ENDMETHOD.

  METHOD get_class_fields.
    DATA lo_class TYPE REF TO cl_abap_classdescr.
    lo_class ?= cl_abap_classdescr=>describe_by_object_ref( io_data ).

    DATA lv_name TYPE string.
    lv_name = lo_class->get_relative_name( ).

    " Check class
    DATA lt_friend TYPE abap_frndtypes_tab.
    lt_friend = lo_class->get_friend_types( ).

    READ TABLE lt_friend TRANSPORTING NO FIELDS
     WITH KEY table_line->absolute_name = '\CLASS=ZCL_AQO_OPTION'.
    IF sy-subrc <> 0.
      MESSAGE s014(zaqo_message) WITH lv_name INTO sy-msgli.
      zcx_aqo_exception=>raise_sys_error( ).
    ENDIF.

    " name type_kind length decimals
    DATA lv_is_stat TYPE abap_bool.
    lv_is_stat = abap_undefined.

    DATA ls_attr TYPE REF TO abap_attrdescr.
    LOOP AT lo_class->attributes REFERENCE INTO ls_attr
       WHERE visibility   = cl_abap_objectdescr=>public
         AND is_read_only = abap_true " <--- Mark as READ-ONLY attributes
         AND is_constant  = abap_false
         AND is_virtual   = abap_false

         " initialize CLASS-DATA or DATA (but not both!)
         " AND is_class     = abap_false

         " super class & child class can have different options! (in that case use only STATIC attributes)
         " Example 1 - IO_DATA = NEW ZCL_SUPER( ), 2 - IO_DATA = NEW ZCL_CHILD( )
         " Or use IR_DATA = ... instead of IO_DATA
         AND is_inherited = abap_false.

      " Check instance or static
      IF lv_is_stat <> abap_undefined AND lv_is_stat <> ls_attr->is_class.
        MESSAGE s014(zaqo_message) WITH ls_attr->name INTO sy-msgli.
        zcx_aqo_exception=>raise_sys_error( ).
      ENDIF.
      lv_is_stat = ls_attr->is_class.

      " And add to list
      INSERT ls_attr->name INTO TABLE rt_declared_field.
    ENDLOOP.
  ENDMETHOD.

  METHOD get_struc_fields.
    DATA lo_struc TYPE REF TO cl_abap_structdescr.
    lo_struc ?= cl_abap_structdescr=>describe_by_data_ref( ir_data ).

    " name type_kind length decimals
    DATA ls_comp TYPE REF TO abap_compdescr.
    LOOP AT lo_struc->components REFERENCE INTO ls_comp.
      " And add to list
      DATA lv_field_name TYPE abap_attrname.
      lv_field_name = ls_comp->name.
      INSERT lv_field_name INTO TABLE rt_declared_field.
    ENDLOOP.
  ENDMETHOD.

**********************************************************************
**********************************************************************
  METHOD add_badi_class.
    DATA:
      ls_badi_cache        LIKE LINE OF mt_badi_cache.
    FIELD-SYMBOLS:
      <lv_badi_class_impl> TYPE zsaqo_f4-badi_class_impl,
      <lv_badi>            TYPE any,
      <lv_badi_prev>       TYPE any,
      <ls_badi_cache>      LIKE LINE OF mt_badi_cache.

    " 1st time in table? if there are duplicates in the option
    ASSIGN COMPONENT zcl_aqo_option=>mc_badi-class_field OF STRUCTURE is_line TO <lv_badi_class_impl>.
    INSERT <lv_badi_class_impl> INTO TABLE mt_badi_class_impl.
    CHECK sy-subrc = 0
      AND <lv_badi_class_impl> IS NOT INITIAL.

    " Create an instance or use existing?
    APPEND INITIAL LINE TO ct_badi ASSIGNING <lv_badi>.

    " Check already created
    READ TABLE mt_badi_cache ASSIGNING <ls_badi_cache>
     WITH TABLE KEY class_name = <lv_badi_class_impl>.
    IF sy-subrc = 0.
      ASSIGN <ls_badi_cache>-class_ref->* TO <lv_badi_prev>.
      <lv_badi> = <lv_badi_prev>.
    ELSE.
      ls_badi_cache-class_name = <lv_badi_class_impl>.
      CREATE OBJECT <lv_badi> TYPE (<lv_badi_class_impl>).
      GET REFERENCE OF <lv_badi> INTO ls_badi_cache-class_ref.
      INSERT ls_badi_cache INTO TABLE mt_badi_cache.
    ENDIF.
  ENDMETHOD.
ENDCLASS.
