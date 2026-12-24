CLASS zcl_abapgit_oo_serializer DEFINITION
  PUBLIC
  CREATE PUBLIC .

  PUBLIC SECTION.
    "! Check the CS includes of all classes of a batch at once
    CLASS-METHODS preload
      IMPORTING
        !it_objects TYPE zcl_abapgit_serialize=>ty_parallel_objects.

    METHODS serialize_abap_clif_source
      IMPORTING
        !is_class_key    TYPE seoclskey
      RETURNING
        VALUE(rt_source) TYPE zif_abapgit_definitions=>ty_string_tt
      RAISING
        zcx_abapgit_exception
        cx_sy_dyn_call_error .
    METHODS are_test_classes_skipped
      RETURNING
        VALUE(rv_return) TYPE abap_bool .
    METHODS serialize_locals_imp
      IMPORTING
        !is_clskey       TYPE seoclskey
      RETURNING
        VALUE(rt_source) TYPE zif_abapgit_definitions=>ty_string_tt
      RAISING
        zcx_abapgit_exception .
    METHODS serialize_locals_def
      IMPORTING
        !is_clskey       TYPE seoclskey
      RETURNING
        VALUE(rt_source) TYPE zif_abapgit_definitions=>ty_string_tt
      RAISING
        zcx_abapgit_exception .
    METHODS serialize_testclasses
      IMPORTING
        !is_clskey       TYPE seoclskey
      RETURNING
        VALUE(rt_source) TYPE zif_abapgit_definitions=>ty_string_tt
      RAISING
        zcx_abapgit_exception .
    METHODS serialize_macros
      IMPORTING
        !is_clskey       TYPE seoclskey
      RETURNING
        VALUE(rt_source) TYPE zif_abapgit_definitions=>ty_string_tt
      RAISING
        zcx_abapgit_exception .
  PROTECTED SECTION.
  PRIVATE SECTION.
    TYPES ty_names TYPE STANDARD TABLE OF seoclsname WITH DEFAULT KEY.
    TYPES:
      BEGIN OF ty_include,
        progname TYPE progname,
        udat     TYPE d,
        utime    TYPE t,
      END OF ty_include,
      ty_includes TYPE SORTED TABLE OF ty_include WITH UNIQUE KEY progname.

    "! Classes of the current batch, and those of them with a current CS include
    CLASS-DATA gt_preloaded TYPE ty_names.
    CLASS-DATA gt_current_cs TYPE ty_names.

    CLASS-METHODS find_current_cs
      IMPORTING
        !it_names         TYPE ty_names
      RETURNING
        VALUE(rt_current) TYPE ty_names.
    CLASS-METHODS is_newest
      IMPORTING
        !iv_cs           TYPE progname
        !it_includes     TYPE ty_includes
      RETURNING
        VALUE(rv_newest) TYPE abap_bool.
    METHODS read_current_cs
      IMPORTING
        !iv_clsname      TYPE seoclsname
      RETURNING
        VALUE(rt_source) TYPE zif_abapgit_definitions=>ty_string_tt.

    DATA mv_skip_testclass TYPE abap_bool .

    METHODS calculate_skip_testclass
      IMPORTING
        !it_source               TYPE zif_abapgit_definitions=>ty_string_tt
      RETURNING
        VALUE(rv_skip_testclass) TYPE abap_bool .
    METHODS serialize_abap_old
      IMPORTING
        !is_clskey       TYPE seoclskey
      RETURNING
        VALUE(rt_source) TYPE zif_abapgit_definitions=>ty_string_tt
      RAISING
        zcx_abapgit_exception .
    METHODS serialize_abap_new
      IMPORTING
        !is_clskey       TYPE seoclskey
      RETURNING
        VALUE(rt_source) TYPE zif_abapgit_definitions=>ty_string_tt
      RAISING
        zcx_abapgit_exception
        cx_sy_dyn_call_error .
    METHODS remove_signatures
      CHANGING
        !ct_source TYPE zif_abapgit_definitions=>ty_string_tt .
    METHODS read_include
      IMPORTING
        !is_clskey       TYPE seoclskey
        !iv_type         TYPE seop_include_ext_app
      RETURNING
        VALUE(rt_source) TYPE seop_source_string
      RAISING
        zcx_abapgit_exception.
    METHODS reduce
      CHANGING
        !ct_source TYPE zif_abapgit_definitions=>ty_string_tt .
ENDCLASS.



CLASS zcl_abapgit_oo_serializer IMPLEMENTATION.


  METHOD are_test_classes_skipped.
    rv_return = mv_skip_testclass.
  ENDMETHOD.


  METHOD calculate_skip_testclass.

    DATA: lv_line1 LIKE LINE OF it_source,
          lv_line2 LIKE LINE OF it_source.

* when creating classes in Eclipse it automatically generates the
* testclass include, but it is not needed, so skip to avoid
* creating an extra file in the repository.
* Also remove it if the content is manually removed, but
* the class still thinks it contains tests

    rv_skip_testclass = abap_false.
    IF lines( it_source ) = 2.
      READ TABLE it_source INDEX 1 INTO lv_line1.
      ASSERT sy-subrc = 0.
      READ TABLE it_source INDEX 2 INTO lv_line2.
      ASSERT sy-subrc = 0.
      IF strlen( lv_line1 ) >= 3 AND lv_line1(3) = '*"*' AND lv_line2 IS INITIAL.
        rv_skip_testclass = abap_true.
      ENDIF.
    ELSEIF lines( it_source ) = 1.
      READ TABLE it_source INDEX 1 INTO lv_line1.
      ASSERT sy-subrc = 0.
      IF lv_line1 IS INITIAL
          OR ( strlen( lv_line1 ) >= 3 AND lv_line1(3) = '*"*' )
          OR ( strlen( lv_line1 ) = 1 AND lv_line1(1) = '*' ).
        rv_skip_testclass = abap_true.
      ENDIF.
    ELSEIF lines( it_source ) = 0.
      rv_skip_testclass = abap_true.
    ENDIF.

  ENDMETHOD.


  METHOD read_include.

    DATA ls_include TYPE progstruc.
    DATA lv_program TYPE syrepid.
    DATA lt_source  TYPE abaptxt255_tab.

    ASSERT iv_type = seop_ext_class_locals_def
      OR iv_type = seop_ext_class_locals_imp
      OR iv_type = seop_ext_class_macros
      OR iv_type = seop_ext_class_testclasses.

    ls_include-rootname = is_clskey-clsname.
    OVERLAY ls_include-rootname WITH '=============================='.
    ls_include-categorya = iv_type(1).
    ls_include-codea = iv_type+1(4).

* it looks like there is an issue in function module SEO_CLASS_GET_INCLUDE_SOURCE
* on 750 kernels, where the READ REPORT without STATE addition does not
* return the active version, this method is a workaround for this issue
    lv_program = ls_include.
    TRY.
        lt_source = zcl_abapgit_factory=>get_sap_report( )->read_report( lv_program ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
* ignore if the report is not found, sometimes the CCDEF include does not exist
    ENDTRY.
    rt_source = lt_source.

  ENDMETHOD.


  METHOD find_current_cs.

    " CL_OO_CLIF_SOURCE returns the CS include if it is up to date, but needs a lock and many reads
    " per class to find out. This is the same rule for many classes at once: no section or method
    " include is newer than the CS include, and the number of methods has not changed

    TYPES: BEGIN OF ty_count,
             clsname TYPE seoclsname,
             methods TYPE i,
           END OF ty_count.

    DATA: lt_classes  TYPE RANGE OF seoclsname,
          ls_class    LIKE LINE OF lt_classes,
          lt_programs TYPE RANGE OF progname,
          ls_program  LIKE LINE OF lt_programs,
          lt_stored   TYPE HASHED TABLE OF ty_count WITH UNIQUE KEY clsname,
          ls_stored   LIKE LINE OF lt_stored,
          lt_actual   TYPE HASHED TABLE OF ty_count WITH UNIQUE KEY clsname methods,
          lt_includes TYPE ty_includes,
          lv_cs       TYPE progname,
          lv_tabname  TYPE tabname VALUE 'SEO_CS_CACHE'.

    ls_class-sign     = 'I'.
    ls_class-option   = 'EQ'.
    ls_program-sign   = 'I'.
    ls_program-option = 'BT'.
    LOOP AT it_names INTO ls_class-low.
      APPEND ls_class TO lt_classes.
      lv_cs           = cl_oo_classname_service=>get_cs_name( ls_class-low ).
      ls_program-low  = lv_cs(30) && 'C'.
      ls_program-high = lv_cs(30) && 'CZ'.
      APPEND ls_program TO lt_programs.
    ENDLOOP.
    IF lt_classes IS INITIAL.
      RETURN.
    ENDIF.

    TRY.
        SELECT clsname no_of_method_impls FROM (lv_tabname) INTO TABLE lt_stored
          WHERE clsname IN lt_classes.
      CATCH cx_sy_dynamic_osql_error.
        RETURN. " table does not exist in older releases
    ENDTRY.
    IF lt_stored IS INITIAL.
      RETURN.
    ENDIF.

    SELECT classname COUNT( * ) FROM tmdir INTO TABLE lt_actual
      WHERE classname IN lt_classes AND methodindx <> 0
      GROUP BY classname. "#EC CI_SUBRC

    " Ranges, because FOR ALL ENTRIES with >= and <= takes seconds on HANA
    SELECT progname udat utime FROM reposrc INTO TABLE lt_includes
      WHERE progname IN lt_programs AND r3state = 'A'. "#EC CI_SUBRC

    LOOP AT lt_stored INTO ls_stored.
      READ TABLE lt_actual FROM ls_stored TRANSPORTING NO FIELDS.
      IF sy-subrc = 0 AND is_newest( iv_cs       = cl_oo_classname_service=>get_cs_name( ls_stored-clsname )
                                     it_includes = lt_includes ) = abap_true.
        APPEND ls_stored-clsname TO rt_current.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD is_newest.

    DATA: ls_cs   LIKE LINE OF it_includes,
          lv_low  TYPE progname,
          lv_high TYPE progname.

    FIELD-SYMBOLS <ls_include> LIKE LINE OF it_includes.

    READ TABLE it_includes INTO ls_cs WITH TABLE KEY progname = iv_cs.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    lv_low  = iv_cs(30) && 'C'.
    lv_high = iv_cs(30) && 'CZ'.
    LOOP AT it_includes ASSIGNING <ls_include>
        WHERE progname BETWEEN lv_low AND lv_high
        AND ( udat > ls_cs-udat OR ( udat = ls_cs-udat AND utime > ls_cs-utime ) ).
      " Local definitions, implementations, macros and tests (CC*) are not part of the CS include
      IF <ls_include>-progname+30(2) <> 'CC'.
        RETURN.
      ENDIF.
    ENDLOOP.

    rv_newest = abap_true.

  ENDMETHOD.


  METHOD preload.

    FIELD-SYMBOLS <ls_object> LIKE LINE OF it_objects.

    CLEAR gt_preloaded.
    LOOP AT it_objects ASSIGNING <ls_object> WHERE tadir-object = 'CLAS'.
      APPEND <ls_object>-tadir-obj_name TO gt_preloaded.
    ENDLOOP.

    gt_current_cs = find_current_cs( gt_preloaded ).

  ENDMETHOD.


  METHOD read_current_cs.

    DATA: lt_names   TYPE ty_names,
          lt_current TYPE ty_names,
          lv_cs      TYPE progname.

    " Use a preloaded result only once, so it cannot become outdated
    DELETE gt_preloaded WHERE table_line = iv_clsname.
    IF sy-subrc = 0.
      lt_current = gt_current_cs.
    ELSE.
      APPEND iv_clsname TO lt_names.
      lt_current = find_current_cs( lt_names ).
    ENDIF.

    READ TABLE lt_current TRANSPORTING NO FIELDS WITH KEY table_line = iv_clsname.
    IF sy-subrc = 0.
      lv_cs = cl_oo_classname_service=>get_cs_name( iv_clsname ).
      READ REPORT lv_cs INTO rt_source STATE 'A'.
    ENDIF.

  ENDMETHOD.


  METHOD reduce.

    DATA: lv_source LIKE LINE OF ct_source,
          lv_found  TYPE abap_bool.


* skip files that only contain the standard comments
    lv_found = abap_false.
    LOOP AT ct_source INTO lv_source.
      IF strlen( lv_source ) >= 3 AND lv_source(3) <> '*"*'.
        lv_found = abap_true.
      ENDIF.
    ENDLOOP.
    IF lv_found = abap_false.
      CLEAR ct_source.
    ENDIF.

  ENDMETHOD.


  METHOD remove_signatures.

* signatures messes up in CL_OO_SOURCE when deserializing and serializing
* within same session

    DATA: lv_begin  TYPE string,
          lv_end    TYPE string,
          lv_remove TYPE abap_bool,
          lv_source LIKE LINE OF ct_source.

    "@TODO: Put under test
    CONCATENATE '* <SIGNATURE>------------------------------------'
      '---------------------------------------------------+'
      INTO lv_begin.

    CONCATENATE '* +------------------------------------------------'
      '--------------------------------------</SIGNATURE>'
      INTO lv_end.

    lv_remove = abap_false.
    LOOP AT ct_source INTO lv_source.
      IF lv_source = lv_begin.
        lv_remove = abap_true.
      ENDIF.
      IF lv_remove = abap_true.
        DELETE ct_source INDEX sy-tabix.
      ENDIF.
      IF lv_source = lv_end.
        lv_remove = abap_false.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD serialize_abap_clif_source.
    rt_source = zcl_abapgit_exit=>get_instance( )->custom_serialize_abap_clif( is_class_key ).
    IF rt_source IS NOT INITIAL.
      RETURN.
    ENDIF.

    rt_source = read_current_cs( is_class_key-clsname ).
    IF rt_source IS INITIAL.
      TRY.
          rt_source = serialize_abap_new( is_class_key ).
        CATCH cx_sy_dyn_call_error.
          rt_source = serialize_abap_old( is_class_key ).
      ENDTRY.
    ENDIF.

    " Call exit again for optional post-processing
    rt_source = zcl_abapgit_exit=>get_instance( )->custom_serialize_abap_clif(
      is_class_key = is_class_key
      it_source    = rt_source ).
  ENDMETHOD.


  METHOD serialize_abap_new.

    DATA: lo_source   TYPE REF TO object,
          lo_instance TYPE REF TO object.

* do not call the class/methods statically, as it will
* give syntax errors on old versions
    CALL METHOD ('CL_OO_FACTORY')=>('CREATE_INSTANCE')
      RECEIVING
        result = lo_instance.

    CALL METHOD lo_instance->('CREATE_CLIF_SOURCE')
      EXPORTING
        clif_name = is_clskey-clsname
        version   = 'A'
      RECEIVING
        result    = lo_source.

    CALL METHOD lo_source->('GET_SOURCE')
      IMPORTING
        source = rt_source.

  ENDMETHOD.


  METHOD serialize_abap_old.
* for old ABAP AS versions
    DATA: lo_source TYPE REF TO object.

    CREATE OBJECT lo_source TYPE ('CL_OO_SOURCE')
      EXPORTING
        clskey             = is_clskey
      EXCEPTIONS
        class_not_existing = 1
        OTHERS             = 2.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise_t100( ).
    ENDIF.

    CALL METHOD lo_source->('READ')
      EXPORTING
        version = 'A'.
    CALL METHOD lo_source->('GET_OLD_SOURCE')
      RECEIVING
        old_source = rt_source.
    remove_signatures( CHANGING ct_source = rt_source ).

  ENDMETHOD.


  METHOD serialize_locals_def.

    rt_source = read_include( is_clskey = is_clskey
                              iv_type = seop_ext_class_locals_def ).

    reduce( CHANGING ct_source = rt_source ).

  ENDMETHOD.


  METHOD serialize_locals_imp.

    rt_source = read_include( is_clskey = is_clskey
                              iv_type = seop_ext_class_locals_imp ).

    reduce( CHANGING ct_source = rt_source ).

  ENDMETHOD.


  METHOD serialize_macros.

    rt_source = read_include( is_clskey = is_clskey
                              iv_type = seop_ext_class_macros ).

    reduce( CHANGING ct_source = rt_source ).

  ENDMETHOD.


  METHOD serialize_testclasses.

    DATA lv_with_unit_tests TYPE seoclassdf-with_unit_tests.

    " Read the flag directly: SEO_CLIF_GET here would fill the SEO buffer with the
    " description in the logon language, which ZCL_ABAPGIT_OBJECT_CLAS->SERIALIZE_XML
    " then gets back instead of the one in the main language
    SELECT SINGLE with_unit_tests FROM seoclassdf INTO lv_with_unit_tests
      WHERE clsname = is_clskey-clsname
        AND version = seoc_version_active.
    IF sy-subrc <> 0 OR lv_with_unit_tests = abap_false.
      mv_skip_testclass = abap_true.
      RETURN.
    ENDIF.

    rt_source = read_include( is_clskey = is_clskey
                              iv_type = seop_ext_class_testclasses ).

    mv_skip_testclass = calculate_skip_testclass( rt_source ).

  ENDMETHOD.
ENDCLASS.
