CLASS ltcl_tests DEFINITION DEFERRED.
CLASS zcl_abapgit_objects_activation DEFINITION LOCAL FRIENDS ltcl_tests.

CLASS ltcl_tests DEFINITION FOR TESTING RISK LEVEL HARMLESS
  DURATION SHORT FINAL.

  PRIVATE SECTION.
    DATA mo_cut TYPE REF TO zcl_abapgit_objects_activation.

    METHODS:
      setup,
      teardown,
      is_active FOR TESTING RAISING zcx_abapgit_exception,
      is_ddic_type FOR TESTING,
      get_ddic_type FOR TESTING RAISING zcx_abapgit_exception,
      inactive_cache FOR TESTING RAISING zcx_abapgit_exception,
      dwinactiv_to_r3tr FOR TESTING.

ENDCLASS.

CLASS ltcl_tests IMPLEMENTATION.

  METHOD setup.
    CREATE OBJECT mo_cut.
  ENDMETHOD.

  METHOD teardown.
    zcl_abapgit_objects_activation=>clear_inactive_cache( ).
  ENDMETHOD.

  METHOD is_active.

    DATA: ls_item     TYPE zif_abapgit_definitions=>ty_item,
          lt_items    TYPE zif_abapgit_definitions=>ty_items_tt,
          lt_checked  TYPE zcl_abapgit_objects_activation=>ty_item_keys,
          lt_inactive TYPE zcl_abapgit_objects_activation=>ty_item_keys.

    " DDIC, exists
    ls_item-obj_type = 'TABL'.
    ls_item-obj_name = 'T000'.

    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->is_active( ls_item )
      exp = abap_true ).

    " DDIC, does not exist
    ls_item-obj_type = 'TABL'.
    ls_item-obj_name = 'TABL_ABAPGIT'.

    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->is_active( ls_item )
      exp = abap_true ).

    " non-DDIC, exists
    ls_item-obj_type = 'PROG'.
    ls_item-obj_name = 'SAPMSYST'.

    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->is_active( ls_item )
      exp = abap_true ).

    ls_item-obj_type = 'SFSW'.
    ls_item-obj_name = 'SRIS_SWITCH_SOURCE_SEARCH'.

    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->is_active( ls_item )
      exp = abap_true ).

    " non-DDIC, does not exist
    ls_item-obj_type = 'FUGR'.
    ls_item-obj_name = 'FUGR_ABAPGIT'.

    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->is_active( ls_item )
      exp = abap_true ).

    " Bulk find_inactive matches single-item is_active for active / non-existing objects
    ls_item-obj_type = 'TABL'.
    ls_item-obj_name = 'T000'.
    INSERT ls_item INTO TABLE lt_items.
    ls_item-obj_type = 'TABL'.
    ls_item-obj_name = 'TABL_ABAPGIT'.
    INSERT ls_item INTO TABLE lt_items.
    ls_item-obj_type = 'PROG'.
    ls_item-obj_name = 'SAPMSYST'.
    INSERT ls_item INTO TABLE lt_items.
    ls_item-obj_type = 'FUGR'.
    ls_item-obj_name = 'FUGR_ABAPGIT'.
    INSERT ls_item INTO TABLE lt_items.

    zcl_abapgit_objects_activation=>find_inactive(
      EXPORTING
        it_items    = lt_items
      IMPORTING
        et_checked  = lt_checked
        et_inactive = lt_inactive ).
    cl_abap_unit_assert=>assert_initial( lt_inactive ).
    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_checked )
      exp = 4 ).

  ENDMETHOD.

  METHOD is_ddic_type.

    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->is_ddic_type( 'TABL' )
      exp = abap_true ).

    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->is_ddic_type( 'PROG' )
      exp = abap_false ).

    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->is_ddic_type( 'DESD' )
      exp = abap_true ).

  ENDMETHOD.

  METHOD get_ddic_type.

    DATA:
      lv_type TYPE ddobjtyp,
      lv_name TYPE ddobjname,
      lv_id   TYPE ddobjectid.

    mo_cut->get_ddic_type(
      EXPORTING
        iv_obj_type = 'TABL'
        iv_obj_name = 'T005'
      IMPORTING
        ev_type     = lv_type
        ev_name     = lv_name
        ev_id       = lv_id ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_type
      exp = 'TABL' ).
    cl_abap_unit_assert=>assert_equals(
      act = lv_name
      exp = 'T005' ).
    cl_abap_unit_assert=>assert_equals(
      act = lv_id
      exp = '' ).

    " index id at +10
    mo_cut->get_ddic_type(
      EXPORTING
        iv_obj_type = 'XINX'
        iv_obj_name = 'T005      Z00'
      IMPORTING
        ev_type     = lv_type
        ev_name     = lv_name
        ev_id       = lv_id ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_type
      exp = 'XINX' ).
    cl_abap_unit_assert=>assert_equals(
      act = lv_name
      exp = 'T005' ).
    cl_abap_unit_assert=>assert_equals(
      act = lv_id
      exp = 'Z00' ).

    " index id at +30
    mo_cut->get_ddic_type(
      EXPORTING
        iv_obj_type = 'XINX'
        iv_obj_name = 'ZLONG_TABLE_NAME              Z99'
      IMPORTING
        ev_type     = lv_type
        ev_name     = lv_name
        ev_id       = lv_id ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_type
      exp = 'XINX' ).
    cl_abap_unit_assert=>assert_equals(
      act = lv_name
      exp = 'ZLONG_TABLE_NAME' ).
    cl_abap_unit_assert=>assert_equals(
      act = lv_id
      exp = 'Z99' ).

  ENDMETHOD.

  METHOD inactive_cache.

    DATA: lt_checked  TYPE zcl_abapgit_objects_activation=>ty_item_keys,
          lt_inactive TYPE zcl_abapgit_objects_activation=>ty_item_keys,
          ls_key      TYPE zcl_abapgit_objects_activation=>ty_item_key,
          ls_item     TYPE zif_abapgit_definitions=>ty_item.

    ls_key-obj_type = 'CLAS'.
    ls_key-obj_name = 'ZCL_TEST_ACTIVE'.
    INSERT ls_key INTO TABLE lt_checked.

    ls_key-obj_type = 'CLAS'.
    ls_key-obj_name = 'ZCL_TEST_INACTIVE'.
    INSERT ls_key INTO TABLE lt_checked.
    INSERT ls_key INTO TABLE lt_inactive.

    zcl_abapgit_objects_activation=>set_inactive_cache(
      it_checked  = lt_checked
      it_inactive = lt_inactive ).

    ls_item-obj_type = 'CLAS'.
    ls_item-obj_name = 'ZCL_TEST_ACTIVE'.
    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_objects_activation=>is_active( ls_item )
      exp = abap_true ).

    ls_item-obj_type = 'CLAS'.
    ls_item-obj_name = 'ZCL_TEST_INACTIVE'.
    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_objects_activation=>is_active( ls_item )
      exp = abap_false ).

    zcl_abapgit_objects_activation=>clear_inactive_cache( ).
    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_objects_activation=>gv_inactive_cached
      exp = abap_false ).

  ENDMETHOD.

  METHOD dwinactiv_to_r3tr.

    DATA lt_candidates TYPE zcl_abapgit_objects_activation=>ty_item_keys.

    " Inactive method implementations are stored by include name
    zcl_abapgit_objects_activation=>dwinactiv_to_r3tr(
      EXPORTING
        iv_object     = 'METH'
        iv_obj_name   = 'ZCL_ABAPGIT_HTML==============CM001'
      CHANGING
        ct_candidates = lt_candidates ).

    READ TABLE lt_candidates TRANSPORTING NO FIELDS
      WITH TABLE KEY obj_type = 'CLAS' obj_name = 'ZCL_ABAPGIT_HTML'.
    cl_abap_unit_assert=>assert_subrc( ).

    CLEAR lt_candidates.
    zcl_abapgit_objects_activation=>dwinactiv_to_r3tr(
      EXPORTING
        iv_object     = 'CINC'
        iv_obj_name   = 'ZCL_ABAPGIT_HTML==============CCIMP'
      CHANGING
        ct_candidates = lt_candidates ).

    READ TABLE lt_candidates TRANSPORTING NO FIELDS
      WITH TABLE KEY obj_type = 'CLAS' obj_name = 'ZCL_ABAPGIT_HTML'.
    cl_abap_unit_assert=>assert_subrc( ).

    CLEAR lt_candidates.
    zcl_abapgit_objects_activation=>dwinactiv_to_r3tr(
      EXPORTING
        iv_object     = 'FUNC'
        iv_obj_name   = 'Z_ABAPGIT_SERIALIZE_BATCH'
      CHANGING
        ct_candidates = lt_candidates ).

    READ TABLE lt_candidates TRANSPORTING NO FIELDS
      WITH TABLE KEY obj_type = 'FUGR' obj_name = 'ZABAPGIT_PARALLEL'.
    cl_abap_unit_assert=>assert_subrc( ).

  ENDMETHOD.

ENDCLASS.
