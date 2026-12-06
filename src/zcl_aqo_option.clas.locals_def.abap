*"* use this source file for any type of declarations (class
*"* definitions, interfaces or type declarations) you need for
*"* components in the private section

CLASS lcl_helper DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS:
      create
        IMPORTING
          iv_is_class  TYPE abap_bool
        EXPORTING
          es_last_call TYPE abap_callstack_line
          eo_opt       TYPE REF TO zcl_aqo_option
          ev_use_cache TYPE abap_bool
          ev_cached    TYPE abap_bool
        CHANGING
          cs_db_key    TYPE zcl_aqo_helper=>ts_db_key,

      "! No SAP GUI: ADT (IF_OO_ADT_CLASSRUN, ABAP Unit), RFC, background
      is_gui_available
        RETURNING VALUE(rv_ok) TYPE abap_bool,

      "! The option as it is in the database now (after CREATE of a program, SAVE, UPDATE)
      "! @parameter ir_data | Declaration of the program: its values are kept too
      cache_write
        IMPORTING io_opt        TYPE REF TO zcl_aqo_option
                  ir_data       TYPE REF TO data   OPTIONAL
                  io_data       TYPE REF TO object OPTIONAL
                  iv_keep_value TYPE abap_bool     DEFAULT abap_false,

      "! Only if it is in the cache already (SAVE and UPDATE of an editor in the same session)
      cache_refresh
        IMPORTING io_opt        TYPE REF TO zcl_aqo_option
                  iv_keep_value TYPE abap_bool,

      "! Values of the same declaration (after CACHE_READ)
      cache_read_values
        IMPORTING io_opt       TYPE REF TO zcl_aqo_option
                  ir_data      TYPE REF TO data
                  io_data      TYPE REF TO object
        RETURNING VALUE(rv_ok) TYPE abap_bool,

      get_decl_name
        IMPORTING ir_data        TYPE REF TO data
                  io_data        TYPE REF TO object
        RETURNING VALUE(rv_name) TYPE string,

      "! DEV: one declaration of an option per session. Two structures or classes for the same option
      "! would change its fields in turn (types created at runtime are not checked)
      check_one_decl
        IMPORTING io_opt  TYPE REF TO zcl_aqo_option
                  ir_data TYPE REF TO data
                  io_data TYPE REF TO object,

      cache_delete
        IMPORTING io_opt TYPE REF TO zcl_aqo_option,

      check_package_exist
        IMPORTING
          iv_package_id TYPE tadir-devclass,

      get_class_fields
        IMPORTING io_data                  TYPE REF TO object
        RETURNING VALUE(rt_declared_field) TYPE zcl_aqo_helper=>abap_attrname_tab,

      get_struc_fields
        IMPORTING ir_data                  TYPE REF TO data
        RETURNING VALUE(rt_declared_field) TYPE zcl_aqo_helper=>abap_attrname_tab,

      get_default_package
        IMPORTING
                  is_stack          TYPE abap_callstack_line
                  iv_is_class       TYPE abap_bool
        RETURNING VALUE(rv_package) TYPE tadir-devclass.

    "! Cache of the session: a program that calls CREATE in a loop reads the database only once
    TYPES:
      BEGIN OF ts_value,
        name  TYPE abap_attrname,
        value TYPE REF TO data,
      END OF ts_value,
      tt_value TYPE STANDARD TABLE OF ts_value WITH DEFAULT KEY,

      BEGIN OF ts_cache,
        package_id  TYPE ztaqo_option-package_id,
        option_id   TYPE ztaqo_option-option_id,
        db_item     TYPE ztaqo_option,
        field_value TYPE zcl_aqo_helper=>tt_field_value,
        decl        TYPE string,   " Absolute name of the type of IR_DATA or IO_DATA
        value       TYPE tt_value, " Values of that declaration
      END OF ts_cache.
    CLASS-DATA:
      mt_cache TYPE HASHED TABLE OF ts_cache WITH UNIQUE KEY package_id option_id,
      mv_gui   TYPE abap_bool VALUE abap_undefined.
    CLASS-METHODS:
      cache_read
        IMPORTING is_db_key    TYPE zcl_aqo_helper=>ts_db_key
                  io_opt       TYPE REF TO zcl_aqo_option
        RETURNING VALUE(rv_ok) TYPE abap_bool.

**********************************************************************
**********************************************************************
    TYPES:
      BEGIN OF ts_badi_cache,
        class_name TYPE zsaqo_f4-badi_class_impl,
        class_ref  TYPE REF TO data,
      END OF ts_badi_cache.

    "! FIND_BADI: the package and the filter of an interface are built once per session.
    "! The same filter (the same type) lets CREATE use the values in the cache
    TYPES:
      BEGIN OF ts_badi_filter,
        interface TYPE seoclsname,
        filter    TYPE string, " Absolute name of the type of IS_FILTER
        package   TYPE tadir-devclass,
        data      TYPE REF TO data,
        struc     TYPE REF TO cl_abap_structdescr,
      END OF ts_badi_filter.

    CLASS-DATA:
      mt_badi_cache  TYPE HASHED TABLE OF ts_badi_cache WITH UNIQUE KEY class_name,
      mt_badi_filter TYPE HASHED TABLE OF ts_badi_filter WITH UNIQUE KEY interface filter.
    DATA:
      mt_badi_class_impl TYPE HASHED TABLE OF zsaqo_f4-badi_class_impl WITH UNIQUE KEY table_line.
    METHODS:
      add_badi_class IMPORTING is_line TYPE any
                     CHANGING  ct_badi TYPE STANDARD TABLE.
ENDCLASS.

CLASS zcl_aqo_option DEFINITION LOCAL FRIENDS lcl_helper.
