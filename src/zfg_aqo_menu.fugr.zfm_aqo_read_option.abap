FUNCTION zfm_aqo_read_option.
*"----------------------------------------------------------------------
*"*"Local Interface:
*"  IMPORTING
*"     VALUE(IV_PACKAGE_ID) TYPE  DEVCLASS
*"     VALUE(IV_OPTION_ID) TYPE  ZDAQO_OPTION_ID
*"  EXPORTING
*"     VALUE(EV_FIELDS) TYPE  XSTRING
*"     VALUE(EV_DESCRIPTION) TYPE  ZDAQO_SHORT_TEXT
*"     VALUE(EV_SYSID) TYPE  SYSYSID
*"     VALUE(EV_MANDT) TYPE  SYMANDT
*"  EXCEPTIONS
*"      NOT_FOUND
*"      NO_AUTHORITY
*"----------------------------------------------------------------------
* Remote read of option values. Used in editor for comparison of
* the same option in different systems (DEV / QAS / PRD).
* RFC_READ_TABLE cannot be used: ZTAQO_OPTION-FIELDS is RAWSTRING
*"----------------------------------------------------------------------

  CLEAR: ev_fields,
         ev_description.
  ev_sysid = sy-sysid.
  ev_mandt = sy-mandt.

  " Authorization check is switched off: option values are not secret and are shown
  " in ZAQO_VIEWER_OLD anyway. The RFC user still needs S_RFC for function group
  " ZFG_AQO_MENU (RFC_TYPE = FUGR, ACTVT = 16).
  " To restrict reading to users with display rights for the table (same as SE16:
  " S_TABU_DIS action 03 for the table authorization group or S_TABU_NAM for ZTAQO_OPTION)
  " uncomment the check below. Exception NO_AUTHORITY is handled in the editor.
*  CALL FUNCTION 'VIEW_AUTHORITY_CHECK'
*    EXPORTING
*      view_action                = 'S'
*      view_name                  = 'ZTAQO_OPTION'
*      no_warning_for_clientindep = abap_true
*    EXCEPTIONS
*      OTHERS                     = 1.
*  IF sy-subrc <> 0.
*    RAISE no_authority.
*  ENDIF.

  SELECT SINGLE fields description INTO (ev_fields, ev_description)
  FROM ztaqo_option
  WHERE package_id = iv_package_id
    AND option_id  = iv_option_id.
  IF sy-subrc <> 0.
    RAISE not_found.
  ENDIF.
ENDFUNCTION.
