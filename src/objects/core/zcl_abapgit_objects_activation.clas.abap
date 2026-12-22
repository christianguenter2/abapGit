CLASS zcl_abapgit_objects_activation DEFINITION
  PUBLIC
  CREATE PUBLIC .

  PUBLIC SECTION.

    TYPES:
      BEGIN OF ty_ddl,
        ddlname TYPE c LENGTH 40,
      END OF ty_ddl,
      ty_ddls TYPE STANDARD TABLE OF ty_ddl WITH DEFAULT KEY,
      BEGIN OF ty_item_key,
        obj_type TYPE tadir-object,
        obj_name TYPE tadir-obj_name,
      END OF ty_item_key,
      ty_item_keys TYPE HASHED TABLE OF ty_item_key WITH UNIQUE KEY obj_type obj_name.

    CLASS-METHODS add
      IMPORTING
        !iv_type       TYPE trobjtype
        !iv_name       TYPE clike
        !iv_delete     TYPE abap_bool DEFAULT abap_false
        !iv_force_clif TYPE abap_bool DEFAULT abap_false
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS add_item
      IMPORTING
        !is_item TYPE zif_abapgit_definitions=>ty_item
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS activate
      IMPORTING
        !iv_ddic TYPE abap_bool DEFAULT abap_false
        !ii_log  TYPE REF TO zif_abapgit_log
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS clear .
    CLASS-METHODS update_where_used_ddls
      IMPORTING
        !it_ddls TYPE ty_ddls
        !ii_log  TYPE REF TO zif_abapgit_log OPTIONAL .
    CLASS-METHODS is_ddic_type
      IMPORTING
        !iv_obj_type     TYPE trobjtype
      RETURNING
        VALUE(rv_result) TYPE abap_bool .
    CLASS-METHODS is_active
      IMPORTING
        !is_item         TYPE zif_abapgit_definitions=>ty_item
      RETURNING
        VALUE(rv_active) TYPE abap_bool
      RAISING
        zcx_abapgit_exception.
    CLASS-METHODS find_inactive
      IMPORTING
        !it_items    TYPE zif_abapgit_definitions=>ty_items_tt
      EXPORTING
        !et_checked  TYPE ty_item_keys
        !et_inactive TYPE ty_item_keys
      RAISING
        zcx_abapgit_exception.
    CLASS-METHODS set_inactive_cache
      IMPORTING
        !it_checked  TYPE ty_item_keys
        !it_inactive TYPE ty_item_keys.
    CLASS-METHODS clear_inactive_cache.
  PROTECTED SECTION.
  PRIVATE SECTION.

    TYPES:
      BEGIN OF ty_classes,
        object  TYPE trobjtype,
        clsname TYPE seoclsname,
      END OF ty_classes.

    CONSTANTS:
      c_domain     TYPE c LENGTH 9  VALUE 'DOMA DOMD',
      c_types      TYPE c LENGTH 55 VALUE 'DTEL DTED TABL TABD SQLT SQLD TTYP TTYD VIEW VIED DRTY',
      c_technset   TYPE c LENGTH 24 VALUE 'TABT VIET SQTT INDX XINX',
      c_f4_objects TYPE c LENGTH 35 VALUE 'SHLP SHLD MCOB MCOD MACO MACD MCID',
      c_enqueue    TYPE c LENGTH 9  VALUE 'ENQU ENQD',
      c_sqsc       TYPE c LENGTH 4  VALUE 'SQSC',
      c_stob       TYPE c LENGTH 4  VALUE 'STOB',
      c_ntab       TYPE c LENGTH 14 VALUE 'NTTT NTTB NTDT',
      c_cds        TYPE c LENGTH 35 VALUE 'DDLS DRUL DTDC DTSC DTEB DESD DTIX',
      c_switches   TYPE c LENGTH 24 VALUE 'SF01 SF02 SFSW SFBS SFBF',
      c_para       TYPE c LENGTH 4  VALUE 'PARA', " can be referenced by DTEL
      c_enhd       TYPE c LENGTH 4  VALUE 'ENHD',
      c_scalarfunc TYPE c LENGTH 9  VALUE 'DSFD DSFI',
      c_aspect     TYPE c LENGTH 4  VALUE 'DRAS'.

    CLASS-DATA:
      gt_classes TYPE STANDARD TABLE OF ty_classes WITH DEFAULT KEY .
    CLASS-DATA:
      gt_objects TYPE TABLE OF dwinactiv .
    CLASS-DATA:
      gt_ddls TYPE ty_ddls .
    CLASS-DATA:
      gv_inactive_cached TYPE abap_bool,
      gt_checked_items   TYPE ty_item_keys,
      gt_inactive_items  TYPE ty_item_keys.

    CLASS-METHODS update_where_used
      IMPORTING
        !ii_log TYPE REF TO zif_abapgit_log.
    CLASS-METHODS use_new_activation_logic
      RETURNING
        VALUE(rv_use_new_activation_logic) TYPE abap_bool .
    CLASS-METHODS activate_new
      IMPORTING
        !iv_ddic TYPE abap_bool DEFAULT abap_false
        !ii_log  TYPE REF TO zif_abapgit_log
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS activate_old
      IMPORTING
        !iv_ddic TYPE abap_bool DEFAULT abap_false
        !ii_log  TYPE REF TO zif_abapgit_log
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS activate_ddic
      IMPORTING
        !ii_log TYPE REF TO zif_abapgit_log
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS add_errors_and_warnings_to_log
      IMPORTING
        !iv_logname TYPE ddmass-logname
        !ii_log     TYPE REF TO zif_abapgit_log
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS add_activation_errors_to_log
      IMPORTING
        !io_checklist       TYPE REF TO cl_wb_checklist
        !ii_log             TYPE REF TO zif_abapgit_log
      RETURNING
        VALUE(rv_try_again) TYPE abap_bool
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS is_ddic_check
      IMPORTING
        !iv_obj_type     TYPE trobjtype
      RETURNING
        VALUE(rv_result) TYPE abap_bool.
    TYPES:
      ty_dwin_type_range TYPE RANGE OF dwinactiv-object,
      BEGIN OF ty_ddic_dyn_def,
        obj_type TYPE tadir-object,
        tabname  TYPE tabname,
        key_col  TYPE fieldname,
      END OF ty_ddic_dyn_def,
      ty_ddic_dyn_defs TYPE HASHED TABLE OF ty_ddic_dyn_def WITH UNIQUE KEY obj_type,
      BEGIN OF ty_name40,
        name TYPE c LENGTH 40,
      END OF ty_name40,
      ty_name40_tt TYPE STANDARD TABLE OF ty_name40 WITH DEFAULT KEY.

    CLASS-METHODS find_inactive_ddic
      IMPORTING
        !it_items    TYPE zif_abapgit_definitions=>ty_items_tt
      CHANGING
        !ct_checked  TYPE ty_item_keys
        !ct_inactive TYPE ty_item_keys
      RAISING
        zcx_abapgit_exception.
    CLASS-METHODS select_ddic_inactive_dyn
      IMPORTING
        !iv_tabname  TYPE tabname
        !iv_key_col  TYPE fieldname
        !it_items    TYPE zif_abapgit_definitions=>ty_items_tt
      CHANGING
        !ct_checked  TYPE ty_item_keys
        !ct_inactive TYPE ty_item_keys
      RAISING
        zcx_abapgit_exception.
    CLASS-METHODS find_inactive_non_ddic
      IMPORTING
        !it_items    TYPE zif_abapgit_definitions=>ty_items_tt
      CHANGING
        !ct_checked  TYPE ty_item_keys
        !ct_inactive TYPE ty_item_keys
      RAISING
        zcx_abapgit_exception.
    CLASS-METHODS build_dwinactiv_type_range
      IMPORTING
        !it_items       TYPE zif_abapgit_definitions=>ty_items_tt
      RETURNING
        VALUE(rt_range) TYPE ty_dwin_type_range.
    CLASS-METHODS add_enho_upgrade_candidates
      IMPORTING
        !it_items      TYPE zif_abapgit_definitions=>ty_items_tt
      CHANGING
        !ct_candidates TYPE ty_item_keys
        !cv_fallback   TYPE abap_bool.
    CLASS-METHODS mark_checked
      IMPORTING
        !it_items   TYPE zif_abapgit_definitions=>ty_items_tt
      CHANGING
        !ct_checked TYPE ty_item_keys.
    CLASS-METHODS dwinactiv_to_r3tr
      IMPORTING
        !iv_object     TYPE dwinactiv-object
        !iv_obj_name   TYPE dwinactiv-obj_name
      CHANGING
        !ct_candidates TYPE ty_item_keys.
    CLASS-METHODS is_non_ddic_active
      IMPORTING
        !is_item         TYPE zif_abapgit_definitions=>ty_item
      RETURNING
        VALUE(rv_active) TYPE abap_bool
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS is_ddic_active
      IMPORTING
        !is_item         TYPE zif_abapgit_definitions=>ty_item
      RETURNING
        VALUE(rv_active) TYPE abap_bool
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS get_ddic_type
      IMPORTING
        !iv_obj_type TYPE clike
        !iv_obj_name TYPE clike
      EXPORTING
        !ev_type     TYPE ddobjtyp
        !ev_name     TYPE ddobjname
        !ev_id       TYPE ddobjectid
      RAISING
        zcx_abapgit_exception.
ENDCLASS.



CLASS zcl_abapgit_objects_activation IMPLEMENTATION.


  METHOD activate.

    " Make sure that all changes are committed since any activation error will lead to a rollback
    COMMIT WORK AND WAIT.

    IF use_new_activation_logic( ) = abap_true.
      activate_new(
        iv_ddic = iv_ddic
        ii_log  = ii_log ).
    ELSE.
      activate_old(
        iv_ddic = iv_ddic
        ii_log  = ii_log ).
    ENDIF.

    IF iv_ddic = abap_true.
      zcl_abapgit_objects_generic=>clear_cache( ).
    ENDIF.

    update_where_used( ii_log ).

  ENDMETHOD.


  METHOD activate_ddic.

    DATA: lt_gentab     TYPE STANDARD TABLE OF dcgentb,
          lv_rc         TYPE sy-subrc,
          ls_gentab     LIKE LINE OF lt_gentab,
          lt_deltab     TYPE STANDARD TABLE OF dcdeltb,
          lt_action_tab TYPE STANDARD TABLE OF dctablres,
          lv_logname    TYPE ddmass-logname.

    FIELD-SYMBOLS: <ls_object> LIKE LINE OF gt_objects.


    LOOP AT gt_objects ASSIGNING <ls_object>.
      " Filter types supported by mass activation
      IF is_ddic_type( <ls_object>-object ) = abap_false.
        CONTINUE.
      ENDIF.
      ls_gentab-tabix = sy-tabix.

      get_ddic_type(
        EXPORTING
          iv_obj_type = <ls_object>-object
          iv_obj_name = <ls_object>-obj_name
        IMPORTING
          ev_type     = ls_gentab-type
          ev_name     = ls_gentab-name
          ev_id       = ls_gentab-indx ).

      INSERT ls_gentab INTO TABLE lt_gentab.
    ENDLOOP.

    IF lt_gentab IS NOT INITIAL.

      lv_logname = |ABAPGIT_{ sy-datum }_{ sy-uzeit }|.

      IF lines( lt_gentab ) = 1.
        ii_log->add_info( |> Mass activating 1 DDIC object| ).
      ELSE.
        ii_log->add_info( |> Mass activating { lines( lt_gentab ) } DDIC objects| ).
      ENDIF.
      ii_log->add_info( |Log name: { lv_logname }| ).

      CALL FUNCTION 'DD_MASS_ACT_C3'
        EXPORTING
          ddmode         = 'O'         " activate changes in Original System
          frcact         = abap_true   " force Activation
          medium         = 'T'         " transport order
          device         = 'T'         " saves to table DDRPH?
          version        = 'M'         " activate newest version
          logname        = lv_logname
          write_log      = abap_true
          log_head_tail  = abap_true
          t_on           = space
          prid           = 1
        IMPORTING
          act_rc         = lv_rc
        TABLES
          gentab         = lt_gentab
          deltab         = lt_deltab
          cnvtab         = lt_action_tab
        EXCEPTIONS
          access_failure = 1
          no_objects     = 2
          locked         = 3
          internal_error = 4
          OTHERS         = 5.

      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise_t100( ).
      ENDIF.

      IF lv_rc > 0.
        add_errors_and_warnings_to_log(
          iv_logname = lv_logname
          ii_log     = ii_log ).
      ENDIF.

      IF lv_rc > 4.
        zcx_abapgit_exception=>raise( 'Activation cancelled. Check the inactive objects.' ).
      ENDIF.

      " Remove objects from activation queue to avoid double activation in activate_old
      LOOP AT lt_gentab INTO ls_gentab.
        DELETE gt_objects WHERE object = ls_gentab-type AND obj_name = ls_gentab-name.
      ENDLOOP.
      DELETE gt_objects WHERE object = 'INDX' OR object = 'XINX' OR object = 'MCID'.

    ENDIF.

  ENDMETHOD.


  METHOD activate_new.

    IF gt_objects IS INITIAL.
      RETURN.
    ENDIF.

    IF iv_ddic = abap_true.

      activate_ddic( ii_log ).

    ELSE.

      activate_old( ii_log ).

    ENDIF.

  ENDMETHOD.


  METHOD activate_old.

    DATA:
      lv_popup     TYPE abap_bool,
      lv_no_ui     TYPE abap_bool,
      lv_try_again TYPE abap_bool,
      lv_msg       TYPE string,
      lo_checklist TYPE REF TO cl_wb_checklist.

    IF gt_objects IS NOT INITIAL.

      IF zcl_abapgit_ui_factory=>get_frontend_services( )->gui_is_available( ) = abap_true.
        IF zcl_abapgit_persist_factory=>get_settings( )->read( )->get_activate_wo_popup( ) = abap_true.
          lv_popup = abap_false.
        ELSE.
          lv_popup = abap_true.
        ENDIF.
      ELSE.
        lv_popup = abap_false.
      ENDIF.

      lv_no_ui = boolc( lv_popup = abap_false ).

      IF iv_ddic = abap_true.
        lv_msg = |(with DDIC)|.
      ENDIF.
      IF lines( gt_objects ) = 1.
        ii_log->add_info( |> Activating 1 object { lv_msg }| ).
      ELSE.
        ii_log->add_info( |> Activating { lines( gt_objects ) } objects { lv_msg }| ).
      ENDIF.

      TRY.
          CALL FUNCTION 'RS_WORKING_OBJECTS_ACTIVATE'
            EXPORTING
              activate_ddic_objects  = iv_ddic
              with_popup             = lv_popup
              ui_decoupled           = lv_no_ui
            IMPORTING
              p_checklist            = lo_checklist
            TABLES
              objects                = gt_objects
            EXCEPTIONS
              excecution_error       = 1
              cancelled              = 2
              insert_into_corr_error = 3
              OTHERS                 = 4 ##FM_SUBRC_OK.
        CATCH cx_sy_dyn_call_param_not_found.
          CALL FUNCTION 'RS_WORKING_OBJECTS_ACTIVATE'
            EXPORTING
              activate_ddic_objects  = iv_ddic
              with_popup             = lv_popup
            IMPORTING
              p_checklist            = lo_checklist
            TABLES
              objects                = gt_objects
            EXCEPTIONS
              excecution_error       = 1
              cancelled              = 2
              insert_into_corr_error = 3
              OTHERS                 = 4 ##FM_SUBRC_OK.
      ENDTRY.
      CASE sy-subrc.
        WHEN 1 OR 3 OR 4.
          zcx_abapgit_exception=>raise_t100( ).
        WHEN 2.
          lv_msg = 'Check the log and inactive objects.'.
          IF lv_popup = abap_false.
            lv_try_again = add_activation_errors_to_log(
              ii_log       = ii_log
              io_checklist = lo_checklist ).
            IF lv_try_again = abap_true.
              lv_msg = 'Turn on "Activation Popup" in "Personal Settings" and try again'.
            ENDIF.
          ENDIF.
          zcx_abapgit_exception=>raise( |Activation cancelled. { lv_msg }| ).
      ENDCASE.

    ENDIF.

  ENDMETHOD.


  METHOD add.

* function group SEWORKINGAREA
* function module RS_INSERT_INTO_WORKING_AREA
* class CL_WB_ACTIVATION_WORK_AREA

    FIELD-SYMBOLS: <ls_object>  TYPE dwinactiv,
                   <ls_ddls>    LIKE LINE OF gt_ddls,
                   <ls_classes> LIKE LINE OF gt_classes.

    IF ( iv_type = 'CLAS' OR iv_type = 'INTF' ) AND iv_force_clif = abap_false.
      APPEND INITIAL LINE TO gt_classes ASSIGNING <ls_classes>.
      <ls_classes>-object  = iv_type.
      <ls_classes>-clsname = iv_name.
    ELSE.
      APPEND INITIAL LINE TO gt_objects ASSIGNING <ls_object>.
      <ls_object>-object     = iv_type.
      <ls_object>-obj_name   = iv_name.
      <ls_object>-delet_flag = iv_delete.
    ENDIF.

    " Mass activation does not write the DDLS where-used index (DDLS_RIS_INDEX)
    IF iv_type = 'DDLS'.
      APPEND INITIAL LINE TO gt_ddls ASSIGNING <ls_ddls>.
      <ls_ddls>-ddlname = iv_name.
    ENDIF.

  ENDMETHOD.


  METHOD add_activation_errors_to_log.

    DATA:
      ls_item    TYPE zif_abapgit_definitions=>ty_item,
      lt_message TYPE swbme_error_tab.

    FIELD-SYMBOLS:
      <lv_msg>     TYPE string,
      <ls_message> LIKE LINE OF lt_message.

    io_checklist->get_error_messages( IMPORTING p_error_tab = lt_message ).

    LOOP AT lt_message ASSIGNING <ls_message> WHERE mtype = 'E'.
      " When activating without popup, includes used in multiple main programs cause error
      " Run again WITH activation popup (see abapGit, Personal Settings)
      IF <ls_message>-message-msgid = 'EU' AND <ls_message>-message-msgno = '404'.
        rv_try_again = abap_true.
      ENDIF.
      CLEAR ls_item.
      IF strlen( <ls_message>-object_text ) > 5.
        ls_item-obj_type = <ls_message>-object_text(4).
        ls_item-obj_name = <ls_message>-object_text+5(*).
      ELSEIF <ls_message>-show_req IS NOT INITIAL.
        ls_item-obj_name = <ls_message>-show_req->object_name.
        SELECT SINGLE tadir FROM euobjedit INTO ls_item-obj_type
          WHERE type = <ls_message>-show_req->object_type.
      ENDIF.
      LOOP AT <ls_message>-mtext ASSIGNING <lv_msg>.
        IF sy-tabix = 1.
          ii_log->add(
            iv_type   = 'E'
            iv_msg    = <lv_msg>
            iv_class  = <ls_message>-message-msgid
            iv_number = <ls_message>-message-msgno
            is_item   = ls_item ).
        ELSE.
          ii_log->add_error(
            iv_msg  = <lv_msg>
            is_item = ls_item ).
        ENDIF.
      ENDLOOP.
    ENDLOOP.

  ENDMETHOD.


  METHOD add_errors_and_warnings_to_log.

    DATA: lt_lines      TYPE STANDARD TABLE OF trlog,
          lv_logname_db TYPE ddprh-protname.

    FIELD-SYMBOLS: <ls_line> LIKE LINE OF lt_lines.


    lv_logname_db = iv_logname.

    CALL FUNCTION 'TR_READ_LOG'
      EXPORTING
        iv_log_type   = 'DB'
        iv_logname_db = lv_logname_db
      TABLES
        et_lines      = lt_lines
      EXCEPTIONS
        invalid_input = 1
        access_error  = 2
        OTHERS        = 3.

    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise_t100( ).
    ENDIF.

    " Only error messages
    DELETE lt_lines WHERE severity <> 'E'
                      AND severity <> 'W'.
    " Remove "Return code..." message
    DELETE lt_lines WHERE class = 'D0' AND number = '319'.

    LOOP AT lt_lines ASSIGNING <ls_line>.
      ii_log->add( iv_msg    = <ls_line>-line
                   iv_type   = <ls_line>-severity
                   iv_class  = <ls_line>-class
                   iv_number = |{ <ls_line>-number }| ).
    ENDLOOP.

    ii_log->add_info( |View complete activation log in program RSPUTPRT (type D, log name { iv_logname })| ).

  ENDMETHOD.


  METHOD add_item.
    add( iv_type = is_item-obj_type
         iv_name = is_item-obj_name ).
  ENDMETHOD.


  METHOD clear.
    CLEAR gt_objects.
    CLEAR gt_classes.
    CLEAR gt_ddls.
  ENDMETHOD.


  METHOD get_ddic_type.

    DATA lv_obj_name TYPE e071-obj_name.

    ev_type = iv_obj_type.

    IF ev_type = 'INDX' OR ev_type = 'XINX' OR ev_type = 'MCID'.
      lv_obj_name = iv_obj_name. "cast

      CALL FUNCTION 'DD_E071_TO_DD'
        EXPORTING
          object        = ev_type
          obj_name      = lv_obj_name
        IMPORTING
          name          = ev_name
          id            = ev_id
        EXCEPTIONS
          illegal_input = 1
          OTHERS        = 2.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise_t100( ).
      ENDIF.
    ELSE.
      ev_name = iv_obj_name.
    ENDIF.

  ENDMETHOD.


  METHOD set_inactive_cache.

    gt_checked_items   = it_checked.
    gt_inactive_items  = it_inactive.
    gv_inactive_cached = abap_true.

  ENDMETHOD.


  METHOD clear_inactive_cache.

    CLEAR: gv_inactive_cached, gt_checked_items, gt_inactive_items.

  ENDMETHOD.


  METHOD is_ddic_check.

    rv_result = boolc( is_ddic_type( iv_obj_type ) = abap_true
      AND c_para     NS iv_obj_type
      AND c_switches NS iv_obj_type ).

  ENDMETHOD.


  METHOD find_inactive.

    DATA: lt_ddic     TYPE zif_abapgit_definitions=>ty_items_tt,
          lt_non_ddic TYPE zif_abapgit_definitions=>ty_items_tt.

    FIELD-SYMBOLS <ls_item> LIKE LINE OF it_items.

    CLEAR: et_checked, et_inactive.
    IF it_items IS INITIAL.
      RETURN.
    ENDIF.

    LOOP AT it_items ASSIGNING <ls_item>.
      IF is_ddic_check( <ls_item>-obj_type ) = abap_true.
        INSERT <ls_item> INTO TABLE lt_ddic.
      ELSE.
        INSERT <ls_item> INTO TABLE lt_non_ddic.
      ENDIF.
    ENDLOOP.

    IF lt_ddic IS NOT INITIAL.
      find_inactive_ddic(
        EXPORTING
          it_items    = lt_ddic
        CHANGING
          ct_checked  = et_checked
          ct_inactive = et_inactive ).
    ENDIF.

    IF lt_non_ddic IS NOT INITIAL.
      find_inactive_non_ddic(
        EXPORTING
          it_items    = lt_non_ddic
        CHANGING
          ct_checked  = et_checked
          ct_inactive = et_inactive ).
    ENDIF.

  ENDMETHOD.


  METHOD mark_checked.

    DATA ls_key TYPE ty_item_key.
    FIELD-SYMBOLS <ls_item> LIKE LINE OF it_items.

    LOOP AT it_items ASSIGNING <ls_item>.
      ls_key-obj_type = <ls_item>-obj_type.
      ls_key-obj_name = <ls_item>-obj_name.
      INSERT ls_key INTO TABLE ct_checked.
    ENDLOOP.

  ENDMETHOD.


  METHOD select_ddic_inactive_dyn.

    DATA: lt_names   TYPE ty_name40_tt,
          ls_name    TYPE ty_name40,
          lt_hits    TYPE ty_name40_tt,
          lv_tabname TYPE string,
          lv_where   TYPE string,
          ls_key     TYPE ty_item_key.

    FIELD-SYMBOLS <ls_item> LIKE LINE OF it_items.

    LOOP AT it_items ASSIGNING <ls_item>.
      ls_name-name = <ls_item>-obj_name.
      APPEND ls_name TO lt_names.
    ENDLOOP.
    IF lt_names IS INITIAL.
      RETURN.
    ENDIF.

    " Keep in this method: SAP CVA (check 1118) only accepts the check in the method of the dynamic SELECT
    TRY.
        lv_tabname = cl_abap_dyn_prg=>check_table_name_str(
          val      = iv_tabname
          packages = '' ).
      CATCH cx_abap_not_a_table cx_abap_not_in_package.
        " Leave items unchecked so parallel workers fall back to is_ddic_active
        RETURN.
    ENDTRY.

    lv_where = |{ iv_key_col } = lt_names-name AND as4local <> 'A'|.
    TRY.
        SELECT (iv_key_col) FROM (lv_tabname) INTO TABLE lt_hits
          FOR ALL ENTRIES IN lt_names
          WHERE (lv_where). "#EC CI_SUBRC
      CATCH cx_sy_dynamic_osql_error.
        " Leave items unchecked so parallel workers fall back to is_ddic_active
        RETURN.
    ENDTRY.

    mark_checked(
      EXPORTING
        it_items   = it_items
      CHANGING
        ct_checked = ct_checked ).

    IF lt_hits IS INITIAL.
      RETURN.
    ENDIF.

    SORT lt_hits BY name.
    LOOP AT it_items ASSIGNING <ls_item>.
      READ TABLE lt_hits TRANSPORTING NO FIELDS WITH KEY name = <ls_item>-obj_name BINARY SEARCH.
      IF sy-subrc = 0 AND is_ddic_active( <ls_item> ) = abap_false.
        ls_key-obj_type = <ls_item>-obj_type.
        ls_key-obj_name = <ls_item>-obj_name.
        INSERT ls_key INTO TABLE ct_inactive.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD find_inactive_ddic.

    TYPES:
      BEGIN OF ty_ddic_name,
        name TYPE ddobjname,
      END OF ty_ddic_name.

    DATA: lt_sorted   TYPE zif_abapgit_definitions=>ty_items_tt,
          lt_bucket   TYPE zif_abapgit_definitions=>ty_items_tt,
          lv_type     TYPE tadir-object,
          lt_names    TYPE STANDARD TABLE OF ty_ddic_name WITH DEFAULT KEY,
          ls_name     TYPE ty_ddic_name,
          lt_hits     TYPE STANDARD TABLE OF ty_ddic_name WITH DEFAULT KEY,
          lt_dyn_defs TYPE ty_ddic_dyn_defs,
          ls_dyn_def  TYPE ty_ddic_dyn_def,
          ls_key      TYPE ty_item_key.

    FIELD-SYMBOLS: <ls_item>    LIKE LINE OF it_items,
                   <ls_bucket>  LIKE LINE OF lt_bucket,
                   <ls_dyn_def> TYPE ty_ddic_dyn_def.

    ls_dyn_def-obj_type = 'DDLS'.
    ls_dyn_def-tabname  = 'DDDDLSRC'.
    ls_dyn_def-key_col  = 'DDLNAME'.
    INSERT ls_dyn_def INTO TABLE lt_dyn_defs.
    ls_dyn_def-obj_type = 'SQSC'.
    ls_dyn_def-tabname  = 'DDSQLSCSRC'.
    ls_dyn_def-key_col  = 'PROGNAME'.
    INSERT ls_dyn_def INTO TABLE lt_dyn_defs.
    ls_dyn_def-obj_type = 'STOB'.
    ls_dyn_def-tabname  = 'DD02B'.
    ls_dyn_def-key_col  = 'STRUCOBJN'.
    INSERT ls_dyn_def INTO TABLE lt_dyn_defs.
    ls_dyn_def-obj_type = 'DRUL'.
    ls_dyn_def-tabname  = 'DDDRUL_HEADER'.
    ls_dyn_def-key_col  = 'NAME'.
    INSERT ls_dyn_def INTO TABLE lt_dyn_defs.
    ls_dyn_def-obj_type = 'DTDC'.
    ls_dyn_def-tabname  = 'DDDTDC_SOURCE'.
    ls_dyn_def-key_col  = 'DTDC_NAME'.
    INSERT ls_dyn_def INTO TABLE lt_dyn_defs.
    ls_dyn_def-obj_type = 'DTSC'.
    ls_dyn_def-tabname  = 'DDDTSC_SOURCE'.
    ls_dyn_def-key_col  = 'DTSC_NAME'.
    INSERT ls_dyn_def INTO TABLE lt_dyn_defs.
    ls_dyn_def-obj_type = 'DTEB'.
    ls_dyn_def-tabname  = 'DDDTEB_HEADER'.
    ls_dyn_def-key_col  = 'BUFFER_NAME'.
    INSERT ls_dyn_def INTO TABLE lt_dyn_defs.
    ls_dyn_def-obj_type = 'DRTY'.
    ls_dyn_def-tabname  = 'DDDRTY_SOURCE'.
    ls_dyn_def-key_col  = 'TYPE_NAME'.
    INSERT ls_dyn_def INTO TABLE lt_dyn_defs.
    ls_dyn_def-obj_type = 'DSFD'.
    ls_dyn_def-tabname  = 'DDDSFD_SOURCE'.
    ls_dyn_def-key_col  = 'SCALAR_FUNCTION_NAME'.
    INSERT ls_dyn_def INTO TABLE lt_dyn_defs.
    ls_dyn_def-obj_type = 'DSFI'.
    ls_dyn_def-tabname  = 'DDDSFI_SOURCE'.
    ls_dyn_def-key_col  = 'IMPLEMENTATION_REFERENCE_NAME'.
    INSERT ls_dyn_def INTO TABLE lt_dyn_defs.
    ls_dyn_def-obj_type = 'DRAS'.
    ls_dyn_def-tabname  = 'DDDRAS_SOURCE'.
    ls_dyn_def-key_col  = 'ASPECT_NAME'.
    INSERT ls_dyn_def INTO TABLE lt_dyn_defs.

    lt_sorted = it_items.
    SORT lt_sorted BY obj_type obj_name.

    LOOP AT lt_sorted ASSIGNING <ls_item>.
      APPEND <ls_item> TO lt_bucket.
      AT END OF obj_type.
        lv_type = <ls_item>-obj_type.
        CLEAR: lt_names, lt_hits.

        READ TABLE lt_dyn_defs ASSIGNING <ls_dyn_def> WITH TABLE KEY obj_type = lv_type.
        IF sy-subrc = 0.
          select_ddic_inactive_dyn(
            EXPORTING
              iv_tabname  = <ls_dyn_def>-tabname
              iv_key_col  = <ls_dyn_def>-key_col
              it_items    = lt_bucket
            CHANGING
              ct_checked  = ct_checked
              ct_inactive = ct_inactive ).
        ELSE.
          LOOP AT lt_bucket ASSIGNING <ls_bucket>.
            ls_name-name = <ls_bucket>-obj_name.
            APPEND ls_name TO lt_names.
          ENDLOOP.

          CASE lv_type.
            WHEN 'DOMA'.
              SELECT domname FROM dd01l INTO TABLE lt_hits
                FOR ALL ENTRIES IN lt_names
                WHERE domname = lt_names-name AND as4local <> 'A'. "#EC CI_SUBRC
            WHEN 'TABL'.
              SELECT tabname FROM dd02l INTO TABLE lt_hits
                FOR ALL ENTRIES IN lt_names
                WHERE tabname = lt_names-name AND as4local <> 'A'. "#EC CI_SUBRC
            WHEN 'DTEL'.
              SELECT rollname FROM dd04l INTO TABLE lt_hits
                FOR ALL ENTRIES IN lt_names
                WHERE rollname = lt_names-name AND as4local <> 'A'. "#EC CI_SUBRC
            WHEN 'VIEW' OR 'ENQU'.
              SELECT viewname FROM dd25l INTO TABLE lt_hits
                FOR ALL ENTRIES IN lt_names
                WHERE viewname = lt_names-name AND as4local <> 'A'. "#EC CI_SUBRC
            WHEN 'SHLP'.
              SELECT shlpname FROM dd30l INTO TABLE lt_hits
                FOR ALL ENTRIES IN lt_names
                WHERE shlpname = lt_names-name AND as4local <> 'A'. "#EC CI_SUBRC
            WHEN 'TTYP'.
              SELECT typename FROM dd40l INTO TABLE lt_hits
                FOR ALL ENTRIES IN lt_names
                WHERE typename = lt_names-name AND as4local <> 'A'. "#EC CI_SUBRC
            WHEN 'TABT' OR 'VIET'.
              SELECT tabname FROM dd09l INTO TABLE lt_hits
                FOR ALL ENTRIES IN lt_names
                WHERE tabname = lt_names-name AND as4local <> 'A'. "#EC CI_SUBRC
            WHEN OTHERS.
              " Omit unbatched DDIC types from ct_checked so parallel workers check them
              CLEAR lt_bucket.
              CONTINUE.
          ENDCASE.

          mark_checked(
            EXPORTING
              it_items   = lt_bucket
            CHANGING
              ct_checked = ct_checked ).

          IF lt_hits IS NOT INITIAL.
            SORT lt_hits BY name.
            LOOP AT lt_bucket ASSIGNING <ls_bucket>.
              READ TABLE lt_hits TRANSPORTING NO FIELDS WITH KEY name = <ls_bucket>-obj_name BINARY SEARCH.
              IF sy-subrc = 0 AND is_ddic_active( <ls_bucket> ) = abap_false.
                ls_key-obj_type = <ls_bucket>-obj_type.
                ls_key-obj_name = <ls_bucket>-obj_name.
                INSERT ls_key INTO TABLE ct_inactive.
              ENDIF.
            ENDLOOP.
          ENDIF.
        ENDIF.
        CLEAR lt_bucket.
      ENDAT.
    ENDLOOP.

  ENDMETHOD.


  METHOD dwinactiv_to_r3tr.

    DATA: ls_e071  TYPE e071,
          ls_tadir TYPE tadir,
          ls_key   TYPE ty_item_key.

    " Direct match for R3TR entries stored under their own type/name
    IF strlen( iv_obj_name ) <= 40.
      ls_key-obj_type = iv_object.
      ls_key-obj_name = iv_obj_name.
      INSERT ls_key INTO TABLE ct_candidates.
    ENDIF.

    " Fast prefix-slice resolution for common LIMU subobjects without calling TR_CHECK_TYPE
    CASE iv_object.
      WHEN 'METH' OR 'CINC' OR 'CPUB' OR 'CPRO' OR 'CPRI' OR 'CLSD'.
        ls_key-obj_type = 'CLAS'.
        ls_key-obj_name = iv_obj_name(30).
        REPLACE ALL OCCURRENCES OF '=' IN ls_key-obj_name WITH ``.
        INSERT ls_key INTO TABLE ct_candidates.
        IF iv_object <> 'METH'.
          ls_key-obj_type = 'INTF'.
          INSERT ls_key INTO TABLE ct_candidates.
        ENDIF.
        RETURN.
      WHEN 'WAPP' OR 'WAPD'.
        ls_key-obj_type = 'WAPA'.
        ls_key-obj_name = iv_obj_name(30).
        INSERT ls_key INTO TABLE ct_candidates.
        RETURN.
      WHEN 'WDYD' OR 'WDYC' OR 'WDYV'.
        ls_key-obj_type = 'WDYN'.
        ls_key-obj_name = iv_obj_name(30).
        INSERT ls_key INTO TABLE ct_candidates.
        RETURN.
    ENDCASE.

    " Resolve remaining LIMU subobjects (PROG, FUGR, etc.) to their R3TR owner
    ls_e071-pgmid    = 'LIMU'.
    ls_e071-object   = iv_object.
    ls_e071-obj_name = iv_obj_name.
    CALL FUNCTION 'TR_CHECK_TYPE'
      EXPORTING
        wi_e071  = ls_e071
      IMPORTING
        we_tadir = ls_tadir.
    IF ls_tadir-object IS NOT INITIAL AND ls_tadir-obj_name IS NOT INITIAL.
      IF ls_tadir-object = 'CLAS'.
        " METH entries are stored by include name, which resolves to the class name padded with '='
        ls_tadir-obj_name = ls_tadir-obj_name(30).
        REPLACE ALL OCCURRENCES OF '=' IN ls_tadir-obj_name WITH ``.
      ENDIF.
      ls_key-obj_type = ls_tadir-object.
      ls_key-obj_name = ls_tadir-obj_name.
      INSERT ls_key INTO TABLE ct_candidates.
    ENDIF.

    " Standalone PROG whose name resembles a FUGR include (e.g. L*) maps to FUGR above
    IF iv_object = 'REPS' OR iv_object = 'CUAD' OR
       iv_object = 'REPT' OR iv_object = 'DYNP'.
      ls_key-obj_type = 'PROG'.
      ls_key-obj_name = iv_obj_name(40).
      INSERT ls_key INTO TABLE ct_candidates.
    ENDIF.

  ENDMETHOD.


  METHOD build_dwinactiv_type_range.

    DATA: lt_types TYPE HASHED TABLE OF dwinactiv-object WITH UNIQUE KEY table_line,
          lv_type  TYPE dwinactiv-object,
          ls_range LIKE LINE OF rt_range.

    FIELD-SYMBOLS <ls_item> LIKE LINE OF it_items.

    LOOP AT it_items ASSIGNING <ls_item>.
      INSERT <ls_item>-obj_type INTO TABLE lt_types.
      CASE <ls_item>-obj_type.
        WHEN 'CLAS'.
          INSERT 'METH' INTO TABLE lt_types.
          INSERT 'CINC' INTO TABLE lt_types.
          INSERT 'CPUB' INTO TABLE lt_types.
          INSERT 'CPRO' INTO TABLE lt_types.
          INSERT 'CPRI' INTO TABLE lt_types.
          INSERT 'CLSD' INTO TABLE lt_types.
          INSERT 'REPS' INTO TABLE lt_types.
          INSERT 'REPT' INTO TABLE lt_types.
        WHEN 'INTF'.
          INSERT 'CPUB' INTO TABLE lt_types.
          INSERT 'CLSD' INTO TABLE lt_types.
          INSERT 'REPS' INTO TABLE lt_types.
          INSERT 'REPT' INTO TABLE lt_types.
        WHEN 'FUGR'.
          INSERT 'FUNC' INTO TABLE lt_types.
          INSERT 'REPS' INTO TABLE lt_types.
          INSERT 'REPT' INTO TABLE lt_types.
          INSERT 'CUAD' INTO TABLE lt_types.
          INSERT 'DYNP' INTO TABLE lt_types.
        WHEN 'PROG'.
          INSERT 'REPS' INTO TABLE lt_types.
          INSERT 'REPT' INTO TABLE lt_types.
          INSERT 'CUAD' INTO TABLE lt_types.
          INSERT 'DYNP' INTO TABLE lt_types.
        WHEN 'WAPA'.
          INSERT 'WAPP' INTO TABLE lt_types.
          INSERT 'WAPD' INTO TABLE lt_types.
        WHEN 'WDYN'.
          INSERT 'WDYD' INTO TABLE lt_types.
          INSERT 'WDYC' INTO TABLE lt_types.
          INSERT 'WDYV' INTO TABLE lt_types.
      ENDCASE.
    ENDLOOP.

    ls_range-sign   = 'I'.
    ls_range-option = 'EQ'.
    LOOP AT lt_types INTO lv_type.
      ls_range-low = lv_type.
      APPEND ls_range TO rt_range.
    ENDLOOP.

  ENDMETHOD.


  METHOD add_enho_upgrade_candidates.

    DATA: lt_names TYPE STANDARD TABLE OF enhname WITH DEFAULT KEY,
          lv_name  TYPE enhname,
          lt_hits  TYPE STANDARD TABLE OF enhname WITH DEFAULT KEY,
          ls_key   TYPE ty_item_key.

    FIELD-SYMBOLS <ls_item> LIKE LINE OF it_items.

    CLEAR cv_fallback.
    LOOP AT it_items ASSIGNING <ls_item> WHERE obj_type = 'ENHO'.
      lv_name = <ls_item>-obj_name.
      APPEND lv_name TO lt_names.
    ENDLOOP.
    IF lt_names IS INITIAL.
      RETURN.
    ENDIF.

    TRY.
        SELECT enhname FROM ('ENHHEADER') INTO TABLE lt_hits
          FOR ALL ENTRIES IN lt_names
          WHERE enhname = lt_names-table_line
            AND upgrade = abap_true. "#EC CI_SUBRC
        LOOP AT lt_hits INTO lv_name.
          ls_key-obj_type = 'ENHO'.
          ls_key-obj_name = lv_name.
          INSERT ls_key INTO TABLE ct_candidates.
        ENDLOOP.

        CLEAR lt_hits.
        SELECT enhname FROM ('ENHOBJ') INTO TABLE lt_hits
          FOR ALL ENTRIES IN lt_names
          WHERE enhname = lt_names-table_line
            AND state   = space
            AND upgrade = abap_true. "#EC CI_SUBRC
        LOOP AT lt_hits INTO lv_name.
          ls_key-obj_type = 'ENHO'.
          ls_key-obj_name = lv_name.
          INSERT ls_key INTO TABLE ct_candidates.
        ENDLOOP.
      CATCH cx_sy_dynamic_osql_error.
        cv_fallback = abap_true.
    ENDTRY.

  ENDMETHOD.


  METHOD find_inactive_non_ddic.

    TYPES:
      BEGIN OF ty_dwinactiv_key,
        object   TYPE dwinactiv-object,
        obj_name TYPE dwinactiv-obj_name,
      END OF ty_dwinactiv_key.

    DATA: lt_dwinactiv     TYPE STANDARD TABLE OF ty_dwinactiv_key WITH DEFAULT KEY,
          lt_dwin_types    TYPE ty_dwin_type_range,
          lt_candidates    TYPE ty_item_keys,
          lv_enho_fallback TYPE abap_bool,
          ls_key           TYPE ty_item_key.

    FIELD-SYMBOLS: <ls_dwin> LIKE LINE OF lt_dwinactiv,
                   <ls_item> LIKE LINE OF it_items.

    lt_dwin_types = build_dwinactiv_type_range( it_items ).
    IF lt_dwin_types IS NOT INITIAL.
      SELECT DISTINCT object obj_name FROM dwinactiv INTO TABLE lt_dwinactiv
        WHERE object IN lt_dwin_types
        ORDER BY object obj_name. "#EC CI_SUBRC
    ENDIF.

    LOOP AT lt_dwinactiv ASSIGNING <ls_dwin>.
      dwinactiv_to_r3tr(
        EXPORTING
          iv_object     = <ls_dwin>-object
          iv_obj_name   = <ls_dwin>-obj_name
        CHANGING
          ct_candidates = lt_candidates ).
    ENDLOOP.

    add_enho_upgrade_candidates(
      EXPORTING
        it_items      = it_items
      CHANGING
        ct_candidates = lt_candidates
        cv_fallback   = lv_enho_fallback ).

    LOOP AT it_items ASSIGNING <ls_item>.
      " WDYC/WDYV (and ENHO if ENHHEADER/ENHOBJ fallback) run in parallel workers instead
      IF <ls_item>-obj_type = 'WDYC' OR <ls_item>-obj_type = 'WDYV'
          OR ( <ls_item>-obj_type = 'ENHO' AND lv_enho_fallback = abap_true ).
        CONTINUE.
      ENDIF.

      ls_key-obj_type = <ls_item>-obj_type.
      ls_key-obj_name = <ls_item>-obj_name.
      INSERT ls_key INTO TABLE ct_checked.

      READ TABLE lt_candidates TRANSPORTING NO FIELDS
        WITH TABLE KEY obj_type = <ls_item>-obj_type obj_name = <ls_item>-obj_name.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.

      IF is_non_ddic_active( <ls_item> ) = abap_false.
        INSERT ls_key INTO TABLE ct_inactive.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD is_active.

    " Checks if object is active or not
    "
    " Note: If object does not exist, this method returns true
    " is_not_inactive might be a better name but we avoid the double negative

    IF gv_inactive_cached = abap_true.
      READ TABLE gt_checked_items TRANSPORTING NO FIELDS
        WITH TABLE KEY obj_type = is_item-obj_type obj_name = is_item-obj_name.
      IF sy-subrc = 0.
        READ TABLE gt_inactive_items TRANSPORTING NO FIELDS
          WITH TABLE KEY obj_type = is_item-obj_type obj_name = is_item-obj_name.
        rv_active = boolc( sy-subrc <> 0 ).
        RETURN.
      ENDIF.
    ENDIF.

    IF is_ddic_check( is_item-obj_type ) = abap_true.
      rv_active = is_ddic_active( is_item ).
    ELSE.
      rv_active = is_non_ddic_active( is_item ).
    ENDIF.

  ENDMETHOD.


  METHOD is_ddic_active.

    DATA:
      lv_type  TYPE ddobjtyp,
      lv_name  TYPE ddobjname,
      lv_id    TYPE ddobjectid,
      lv_state TYPE ddgotstate.

    get_ddic_type(
      EXPORTING
        iv_obj_type = is_item-obj_type
        iv_obj_name = is_item-obj_name
      IMPORTING
        ev_type     = lv_type
        ev_name     = lv_name
        ev_id       = lv_id ).

    " Check if an inactive version of the DDIC object exists
    " state = 'A' checks if an active version exists but does not detect new or modified objects
    " state = 'M' checks for all possible versions so we can find out if an inactive one exists
    " See documentation of the function module
    CALL FUNCTION 'DDIF_STATE_GET'
      EXPORTING
        type          = lv_type
        name          = lv_name
        id            = lv_id
        state         = 'M'
      IMPORTING
        gotstate      = lv_state
      EXCEPTIONS
        illegal_input = 1
        OTHERS        = 2.

    rv_active = boolc( sy-subrc = 0 AND ( lv_state = '' OR lv_state = 'A' ) ).

  ENDMETHOD.


  METHOD is_ddic_type.

    " Determine if object can be handled by mass activation (see RADMASUTC form ma_tab_check)

    rv_result = abap_true.

    IF c_domain   NS iv_obj_type AND c_types      NS iv_obj_type AND
       c_technset NS iv_obj_type AND c_f4_objects NS iv_obj_type AND
       c_enqueue  NS iv_obj_type AND c_sqsc       NS iv_obj_type AND
       c_stob     NS iv_obj_type AND c_ntab       NS iv_obj_type AND
       c_cds      NS iv_obj_type AND c_para       NS iv_obj_type AND
       c_switches NS iv_obj_type AND iv_obj_type <> c_enhd       AND
       c_aspect   NS iv_obj_type AND c_scalarfunc NS iv_obj_type.
      rv_result = abap_false.
    ENDIF.

  ENDMETHOD.


  METHOD is_non_ddic_active.

    DATA:
      lt_messages TYPE STANDARD TABLE OF sprot_u WITH DEFAULT KEY,
      ls_e071     TYPE e071,
      lt_e071     TYPE STANDARD TABLE OF e071 WITH DEFAULT KEY.

    ls_e071-object   = is_item-obj_type.
    ls_e071-obj_name = is_item-obj_name.
    INSERT ls_e071 INTO TABLE lt_e071.

    CALL FUNCTION 'RS_INACTIVE_OBJECTS_WARNING'
      EXPORTING
        suppress_protocol         = abap_false
        with_program_includes     = abap_false
        suppress_dictionary_check = abap_false
      TABLES
        p_e071                    = lt_e071
        p_xmsg                    = lt_messages.

    rv_active = boolc( lt_messages IS INITIAL ).

  ENDMETHOD.


  METHOD update_where_used.

    DATA: ls_class   LIKE LINE OF gt_classes,
          lo_cross   TYPE REF TO cl_wb_crossreference,
          ls_item    TYPE zif_abapgit_definitions=>ty_item,
          lv_msg     TYPE string,
          lv_error   TYPE c LENGTH 1,
          lv_include TYPE syrepid.

    LOOP AT gt_classes INTO ls_class.
      CASE ls_class-object.
        WHEN 'CLAS'.
          lv_include = cl_oo_classname_service=>get_classpool_name( ls_class-clsname ).
        WHEN 'INTF'.
          lv_include = cl_oo_classname_service=>get_interfacepool_name( ls_class-clsname ).
      ENDCASE.

      CREATE OBJECT lo_cross
        EXPORTING
          p_name    = lv_include
          p_include = lv_include.

      lo_cross->index_actualize( IMPORTING p_error = lv_error ).

      IF lv_error = abap_true.
        ls_item-obj_type = ls_class-object.
        ls_item-obj_name = ls_class-clsname.
        lv_msg = |Error updating where-used list for { ls_item-obj_type } { ls_item-obj_name }.|
          && | Check for syntax errors|.
        ii_log->add(
          iv_msg  = lv_msg
          is_item = ls_item ).
      ENDIF.
    ENDLOOP.

    update_where_used_ddls(
      it_ddls = gt_ddls
      ii_log  = ii_log ).
    CLEAR gt_ddls.

  ENDMETHOD.


  METHOD update_where_used_ddls.

    " Same call as the after-import program SAPRSEUT (form handle_index_for_ddl_sources).
    " Handles created, changed and deleted DDLS.
    " Dynamic, since the DDLS RIS index does not exist on every release.
    DATA lx_error TYPE REF TO cx_root.

    IF it_ddls IS INITIAL.
      RETURN.
    ENDIF.

    TRY.
        CALL METHOD ('CL_WB_DDLS_RIS_INDEXER')=>('UPDATE_INDEX_FOR_MULTIPLE_DDLS')
          EXPORTING
            ddl_names = it_ddls.
      CATCH cx_sy_dyn_call_error.
        " Index API not available on this release
        RETURN.
      CATCH cx_root INTO lx_error.
        IF ii_log IS BOUND.
          ii_log->add_warning( |Error updating where-used list for DDL sources: { lx_error->get_text( ) }| ).
        ENDIF.
    ENDTRY.

  ENDMETHOD.


  METHOD use_new_activation_logic.

    IF zcl_abapgit_factory=>get_function_module( )->function_exists( 'DD_MASS_ACT_C3' ) = abap_true.
      rv_use_new_activation_logic = abap_true.
    ENDIF.

  ENDMETHOD.
ENDCLASS.
