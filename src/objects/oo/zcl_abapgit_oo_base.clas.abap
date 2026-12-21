CLASS zcl_abapgit_oo_base DEFINITION
  PUBLIC
  ABSTRACT
  CREATE PROTECTED.

  PUBLIC SECTION.

    INTERFACES zif_abapgit_oo_object_fnc .
    CONSTANTS c_cp_program_type TYPE c LENGTH 1 VALUE 'K'.
    CONSTANTS c_include_program_type TYPE c LENGTH 1 VALUE 'I'.
    CONSTANTS c_ip_program_type TYPE c LENGTH 1 VALUE 'J'.

    CLASS-METHODS preload
      IMPORTING
        !it_objects TYPE zcl_abapgit_serialize=>ty_parallel_objects.
    CLASS-METHODS clear_preload.
    CLASS-METHODS get_local_include_name
      IMPORTING
        !iv_clsname       TYPE seoclsname
        !iv_type          TYPE seop_include_ext_app
      RETURNING
        VALUE(rv_program) TYPE progname.
    CLASS-METHODS get_textpool_languages
      IMPORTING
        !iv_prog            TYPE progname
        !iv_main_langu      TYPE sy-langu
        !it_langu_filter    TYPE zif_abapgit_environment=>ty_system_language_filter
      RETURNING
        VALUE(rt_languages) TYPE zif_abapgit_definitions=>ty_sap_langu_tab.
    CLASS-METHODS get_docu_languages
      IMPORTING
        !iv_id              TYPE dokhl-id
        !iv_clsname         TYPE seoclsname
        !iv_main_langu      TYPE sy-langu
        !it_langu_filter    TYPE zif_abapgit_environment=>ty_system_language_filter OPTIONAL
      RETURNING
        VALUE(rt_languages) TYPE zif_abapgit_definitions=>ty_sap_langu_tab.

  PROTECTED SECTION.
    CLASS-METHODS:
      convert_attrib_to_vseoattrib
        IMPORTING iv_clsname           TYPE seoclsname
                  it_attributes        TYPE zif_abapgit_oo_object_fnc=>ty_obj_attribute_tt
        RETURNING VALUE(rt_vseoattrib) TYPE seoo_attributes_r.

  PRIVATE SECTION.
    TYPES:
      BEGIN OF ty_d010tinf,
        prog     TYPE progname,
        language TYPE spras,
      END OF ty_d010tinf,
      BEGIN OF ty_dokhl_key,
        id     TYPE dokhl-id,
        object TYPE dokhl-object,
      END OF ty_dokhl_key,
      BEGIN OF ty_dokhl,
        id     TYPE dokhl-id,
        object TYPE dokhl-object,
        langu  TYPE dokhl-langu,
      END OF ty_dokhl,
      BEGIN OF ty_preloaded_attr,
        clsname   TYPE seoclsname,
        cmpname   TYPE seocmpname,
        attbusobj TYPE seobusobj,
        attkeyfld TYPE seokeyfld,
        exposure  TYPE seoexpose,
      END OF ty_preloaded_attr,

      " Keep the requested keys even when a query returns no rows.
      BEGIN OF ty_batch,
        classes    TYPE HASHED TABLE OF seoclsname WITH UNIQUE KEY table_line,
        objects    TYPE HASHED TABLE OF seoclsname WITH UNIQUE KEY table_line,
        classpools TYPE HASHED TABLE OF progname WITH UNIQUE KEY table_line,
        includes   TYPE HASHED TABLE OF progname WITH UNIQUE KEY table_line,
        docu_keys  TYPE HASHED TABLE OF ty_dokhl_key WITH UNIQUE KEY id object,
        d010tinf   TYPE SORTED TABLE OF ty_d010tinf WITH UNIQUE KEY prog language,
        dokhl      TYPE SORTED TABLE OF ty_dokhl WITH UNIQUE KEY id object langu,
        attributes TYPE SORTED TABLE OF ty_preloaded_attr WITH NON-UNIQUE KEY clsname cmpname,
        compotx    TYPE SORTED TABLE OF seocompotx WITH UNIQUE KEY clsname cmpname langu,
        subcotx    TYPE SORTED TABLE OF seosubcotx WITH UNIQUE KEY clsname cmpname sconame langu,
      END OF ty_batch.

    CONSTANTS c_docu_state_active TYPE dokstate VALUE 'A'. " See include SDOC_CONSTANTS

    CLASS-DATA gs_batch TYPE ty_batch.

    DATA mv_skip_test_classes TYPE abap_bool .

    CLASS-METHODS build_local_include_name
      IMPORTING
        !iv_clsname       TYPE seoclsname
        !iv_type          TYPE seop_include_ext_app
      RETURNING
        VALUE(rv_program) TYPE progname.

ENDCLASS.



CLASS ZCL_ABAPGIT_OO_BASE IMPLEMENTATION.


  METHOD build_local_include_name.

    DATA ls_include TYPE progstruc.

    ls_include-rootname  = iv_clsname.
    OVERLAY ls_include-rootname WITH '=============================='.
    ls_include-categorya = iv_type(1).
    ls_include-codea     = iv_type+1(4).

    rv_program = ls_include.

  ENDMETHOD.


  METHOD clear_preload.

    CLEAR gs_batch.

  ENDMETHOD.


  METHOD get_docu_languages.

    FIELD-SYMBOLS <ls_row> LIKE LINE OF gs_batch-dokhl.

    READ TABLE gs_batch-docu_keys TRANSPORTING NO FIELDS
      WITH TABLE KEY id = iv_id object = iv_clsname.
    IF sy-subrc <> 0.
      SELECT DISTINCT langu FROM dokhl INTO TABLE rt_languages
        WHERE id     = iv_id
          AND object = iv_clsname
          AND langu IN it_langu_filter
          AND langu <> iv_main_langu
        ORDER BY langu.
      RETURN.
    ENDIF.

    LOOP AT gs_batch-dokhl ASSIGNING <ls_row> WHERE id = iv_id AND object = iv_clsname.
      IF <ls_row>-langu IN it_langu_filter AND <ls_row>-langu <> iv_main_langu.
        APPEND <ls_row>-langu TO rt_languages.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD get_local_include_name.

    rv_program = build_local_include_name( iv_clsname = iv_clsname
                                           iv_type    = iv_type ).

    READ TABLE gs_batch-classes TRANSPORTING NO FIELDS WITH TABLE KEY table_line = iv_clsname.
    IF sy-subrc = 0.
      READ TABLE gs_batch-includes TRANSPORTING NO FIELDS WITH TABLE KEY table_line = rv_program.
      IF sy-subrc <> 0.
        CLEAR rv_program.
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD get_textpool_languages.

    FIELD-SYMBOLS <ls_row> LIKE LINE OF gs_batch-d010tinf.

    READ TABLE gs_batch-classpools TRANSPORTING NO FIELDS WITH TABLE KEY table_line = iv_prog.
    IF sy-subrc <> 0.
      SELECT DISTINCT language FROM d010tinf INTO TABLE rt_languages
        WHERE r3state = 'A'
          AND prog    = iv_prog
          AND ( language IN it_langu_filter OR language = iv_main_langu )
        ORDER BY language.
      RETURN.
    ENDIF.

    LOOP AT gs_batch-d010tinf ASSIGNING <ls_row> WHERE prog = iv_prog.
      IF <ls_row>-language IN it_langu_filter OR <ls_row>-language = iv_main_langu.
        APPEND <ls_row>-language TO rt_languages.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD preload.

    DATA: lt_inc_names TYPE STANDARD TABLE OF progname WITH DEFAULT KEY,
          ls_docu_key  TYPE ty_dokhl_key,
          lv_clsname   TYPE seoclsname.

    FIELD-SYMBOLS <ls_object> LIKE LINE OF it_objects.

    clear_preload( ).

    LOOP AT it_objects ASSIGNING <ls_object>.
      lv_clsname = <ls_object>-tadir-obj_name.
      CASE <ls_object>-tadir-object.
        WHEN 'CLAS'.
          ls_docu_key-id = 'CL'.
          INSERT lv_clsname INTO TABLE gs_batch-classes.
        WHEN 'INTF'.
          ls_docu_key-id = 'IF'.
        WHEN OTHERS.
          CONTINUE.
      ENDCASE.
      ls_docu_key-object = lv_clsname.
      INSERT ls_docu_key INTO TABLE gs_batch-docu_keys.
      INSERT lv_clsname INTO TABLE gs_batch-objects.
    ENDLOOP.

    IF gs_batch-objects IS INITIAL.
      RETURN.
    ENDIF.

    LOOP AT gs_batch-classes INTO lv_clsname.
      INSERT cl_oo_classname_service=>get_classpool_name( lv_clsname ) INTO TABLE gs_batch-classpools.
      APPEND build_local_include_name( iv_clsname = lv_clsname
                                       iv_type    = seop_ext_class_locals_def ) TO lt_inc_names.
      APPEND build_local_include_name( iv_clsname = lv_clsname
                                       iv_type    = seop_ext_class_locals_imp ) TO lt_inc_names.
      APPEND build_local_include_name( iv_clsname = lv_clsname
                                       iv_type    = seop_ext_class_macros ) TO lt_inc_names.
      APPEND build_local_include_name( iv_clsname = lv_clsname
                                       iv_type    = seop_ext_class_testclasses ) TO lt_inc_names.
    ENDLOOP.

    IF gs_batch-classes IS NOT INITIAL.
      SELECT progname FROM reposrc INTO TABLE gs_batch-includes
        FOR ALL ENTRIES IN lt_inc_names
        WHERE progname = lt_inc_names-table_line
          AND r3state  = 'A'. "#EC CI_SUBRC

      SELECT prog language FROM d010tinf INTO TABLE gs_batch-d010tinf
        FOR ALL ENTRIES IN gs_batch-classpools
        WHERE prog    = gs_batch-classpools-table_line
          AND r3state = 'A'. "#EC CI_SUBRC

      SELECT clsname cmpname attbusobj attkeyfld exposure FROM seocompodf INTO TABLE gs_batch-attributes
        FOR ALL ENTRIES IN gs_batch-classes
        WHERE clsname = gs_batch-classes-table_line
          AND ( attbusobj <> space OR attkeyfld <> space )
          AND version = '1'. "#EC CI_SUBRC
    ENDIF.

    SELECT id object langu FROM dokhl INTO TABLE gs_batch-dokhl
      FOR ALL ENTRIES IN gs_batch-docu_keys
      WHERE id     = gs_batch-docu_keys-id
        AND object = gs_batch-docu_keys-object. "#EC CI_SUBRC

    SELECT * FROM seocompotx INTO TABLE gs_batch-compotx
      FOR ALL ENTRIES IN gs_batch-objects
      WHERE clsname  = gs_batch-objects-table_line
        AND descript <> ''. "#EC CI_SUBRC

    SELECT * FROM seosubcotx INTO TABLE gs_batch-subcotx
      FOR ALL ENTRIES IN gs_batch-objects
      WHERE clsname  = gs_batch-objects-table_line
        AND descript <> ''. "#EC CI_SUBRC

  ENDMETHOD.


  METHOD convert_attrib_to_vseoattrib.
    FIELD-SYMBOLS: <ls_attribute>  LIKE LINE OF it_attributes,
                   <ls_vseoattrib> LIKE LINE OF rt_vseoattrib.

    LOOP AT it_attributes ASSIGNING <ls_attribute>.
      INSERT INITIAL LINE INTO TABLE rt_vseoattrib ASSIGNING <ls_vseoattrib>.
      MOVE-CORRESPONDING <ls_attribute> TO <ls_vseoattrib>.
      <ls_vseoattrib>-clsname = iv_clsname.
      <ls_vseoattrib>-state = seoc_state_implemented.
      <ls_vseoattrib>-exposure = <ls_attribute>-exposure.
      UNASSIGN <ls_vseoattrib>.
    ENDLOOP.
    UNASSIGN <ls_attribute>.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~add_to_activation_list.
    zcl_abapgit_objects_activation=>add_item( is_item ).
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~create.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~create_documentation.
    CALL FUNCTION 'DOCU_UPD'
      EXPORTING
        id            = iv_id
        langu         = iv_language
        object        = iv_object_name
        no_masterlang = iv_no_masterlang
        state         = c_docu_state_active
      TABLES
        line          = it_lines
      EXCEPTIONS
        ret_code      = 1
        OTHERS        = 2.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise_t100( ).
    ENDIF.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~create_sotr.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~delete.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~delete_documentation.
    CALL FUNCTION 'DOCU_DEL'
      EXPORTING
        id       = iv_id
        langu    = iv_language
        object   = iv_object_name
        typ      = 'E'
      EXCEPTIONS
        ret_code = 1
        OTHERS   = 2.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( 'Error from DOCU_DEL' ).
    ENDIF.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~deserialize_source.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~exists.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~generate_locals.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~get_class_properties.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~get_includes.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~get_interface_properties.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~get_skip_test_classes.
    rv_skip = mv_skip_test_classes.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~insert_text_pool.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_attributes.
    DATA ls_attr LIKE LINE OF rt_attributes.
    FIELD-SYMBOLS <ls_preloaded> LIKE LINE OF gs_batch-attributes.

    READ TABLE gs_batch-classes TRANSPORTING NO FIELDS WITH TABLE KEY table_line = iv_object_name.
    IF sy-subrc = 0.
      LOOP AT gs_batch-attributes ASSIGNING <ls_preloaded> WHERE clsname = iv_object_name.
        MOVE-CORRESPONDING <ls_preloaded> TO ls_attr.
        APPEND ls_attr TO rt_attributes.
      ENDLOOP.
      RETURN.
    ENDIF.

    SELECT cmpname attbusobj attkeyfld exposure
      FROM seocompodf
      INTO CORRESPONDING FIELDS OF TABLE rt_attributes
      WHERE clsname = iv_object_name
        AND ( attbusobj <> space OR attkeyfld <> space )
        AND version = '1'
      ORDER BY PRIMARY KEY.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_descriptions_class.
    FIELD-SYMBOLS <ls_description> LIKE LINE OF rt_descriptions.

    " Only translations i.e. not the main language
    SELECT * FROM seoclasstx INTO TABLE rt_descriptions
            WHERE clsname   = iv_object_name
              AND langu    <> iv_language
              AND descript <> ''
            ORDER BY PRIMARY KEY.                         "#EC CI_SUBRC

    LOOP AT rt_descriptions ASSIGNING <ls_description>.
      CLEAR <ls_description>-clsname.
    ENDLOOP.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_descriptions_compo.
    FIELD-SYMBOLS <ls_description> LIKE LINE OF rt_descriptions.

    READ TABLE gs_batch-objects TRANSPORTING NO FIELDS WITH TABLE KEY table_line = iv_object_name.
    IF sy-subrc = 0.
      LOOP AT gs_batch-compotx ASSIGNING <ls_description> WHERE clsname = iv_object_name.
        IF iv_language IS INITIAL OR <ls_description>-langu = iv_language.
          APPEND <ls_description> TO rt_descriptions.
        ENDIF.
      ENDLOOP.
    ELSEIF iv_language IS INITIAL.
      " load all languages
      SELECT * FROM seocompotx INTO TABLE rt_descriptions
             WHERE clsname   = iv_object_name
               AND descript <> ''
             ORDER BY PRIMARY KEY.                        "#EC CI_SUBRC
    ELSE.
      " load main language
      SELECT * FROM seocompotx INTO TABLE rt_descriptions
              WHERE clsname   = iv_object_name
                AND langu     = iv_language
                AND descript <> ''
              ORDER BY PRIMARY KEY.                       "#EC CI_SUBRC
    ENDIF.

    LOOP AT rt_descriptions ASSIGNING <ls_description>.
      CLEAR <ls_description>-clsname.
    ENDLOOP.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_descriptions_subco.
    FIELD-SYMBOLS <ls_description> LIKE LINE OF rt_descriptions.

    READ TABLE gs_batch-objects TRANSPORTING NO FIELDS WITH TABLE KEY table_line = iv_object_name.
    IF sy-subrc = 0.
      LOOP AT gs_batch-subcotx ASSIGNING <ls_description> WHERE clsname = iv_object_name.
        IF iv_language IS INITIAL OR <ls_description>-langu = iv_language.
          APPEND <ls_description> TO rt_descriptions.
        ENDIF.
      ENDLOOP.
    ELSEIF iv_language IS INITIAL.
      " load all languages
      SELECT * FROM seosubcotx INTO TABLE rt_descriptions
             WHERE clsname   = iv_object_name
               AND descript <> ''
             ORDER BY PRIMARY KEY.                        "#EC CI_SUBRC
    ELSE.
      " load main language
      SELECT * FROM seosubcotx INTO TABLE rt_descriptions
              WHERE clsname   = iv_object_name
                AND langu     = iv_language
                AND descript <> ''
              ORDER BY PRIMARY KEY.                       "#EC CI_SUBRC
    ENDIF.

    LOOP AT rt_descriptions ASSIGNING <ls_description>.
      CLEAR <ls_description>-clsname.
    ENDLOOP.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_documentation.
    DATA: lv_state TYPE dokstate,
          lt_lines TYPE tlinetab.

    READ TABLE gs_batch-docu_keys TRANSPORTING NO FIELDS
      WITH TABLE KEY id = iv_id object = iv_object_name.
    IF sy-subrc = 0.
      READ TABLE gs_batch-dokhl TRANSPORTING NO FIELDS
        WITH TABLE KEY id = iv_id object = iv_object_name langu = iv_language.
      IF sy-subrc <> 0.
        RETURN.
      ENDIF.
    ENDIF.

    CALL FUNCTION 'DOCU_GET'
      EXPORTING
        id                     = iv_id
        langu                  = iv_language
        object                 = iv_object_name
        version_active_or_last = space " retrieve active version
      IMPORTING
        dokstate               = lv_state
      TABLES
        line                   = lt_lines
      EXCEPTIONS
        no_docu_on_screen      = 1
        no_docu_self_def       = 2
        no_docu_temp           = 3
        ret_code               = 4
        OTHERS                 = 5.
    IF sy-subrc = 0 AND lv_state = c_docu_state_active.
      rt_lines = lt_lines.
    ELSE.
      CLEAR rt_lines.
    ENDIF.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_sotr.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_superclass.
    SELECT SINGLE refclsname FROM seometarel INTO rv_superclass
      WHERE clsname = iv_classname
        AND reltype = '2'.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_text_pool.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~serialize_abap.
    DATA lo_oo_serializer TYPE REF TO zcl_abapgit_oo_serializer.
    CREATE OBJECT lo_oo_serializer.
    CASE iv_type.
      WHEN seop_ext_class_locals_def.
        rt_source = lo_oo_serializer->serialize_locals_def( is_class_key ).
      WHEN seop_ext_class_locals_imp.
        rt_source = lo_oo_serializer->serialize_locals_imp( is_class_key ).
      WHEN seop_ext_class_macros.
        rt_source = lo_oo_serializer->serialize_macros( is_class_key ).
      WHEN seop_ext_class_testclasses.
        rt_source = lo_oo_serializer->serialize_testclasses( is_class_key ).
        mv_skip_test_classes = lo_oo_serializer->are_test_classes_skipped( ).
      WHEN OTHERS.
        rt_source = lo_oo_serializer->serialize_abap_clif_source( is_class_key ).
    ENDCASE.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~syntax_check.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~update_descriptions_class.
    DATA lt_descriptions LIKE it_descriptions.
    DATA ls_description LIKE LINE OF it_descriptions.

    " Make sure we keep main language
    SELECT * FROM seoclasstx INTO TABLE lt_descriptions
      WHERE clsname = is_key-clsname AND langu = iv_language
      ORDER BY PRIMARY KEY.

    LOOP AT it_descriptions INTO ls_description WHERE langu <> iv_language.
      ls_description-clsname = is_key-clsname.
      INSERT ls_description INTO TABLE lt_descriptions.
    ENDLOOP.

    DELETE FROM seoclasstx WHERE clsname = is_key-clsname. "#EC CI_SUBRC
    INSERT seoclasstx FROM TABLE lt_descriptions.         "#EC CI_SUBRC
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~update_descriptions_compo.
    DATA lt_descriptions LIKE it_descriptions.
    DATA lt_components   TYPE seo_components.
    DATA ls_description  LIKE LINE OF it_descriptions.
    DATA lv_lang         TYPE tadir-masterlang.

    FIELD-SYMBOLS <ls_description> LIKE LINE OF it_descriptions.
    FIELD-SYMBOLS <ls_component> TYPE vseocompdf.

    lt_descriptions = it_descriptions.
    LOOP AT lt_descriptions ASSIGNING <ls_description>.
      <ls_description>-clsname = is_key-clsname.
    ENDLOOP.

    " make sure to not damage VSEO* views by deleting texts of all components - an empty text must be kept!!
    SELECT * FROM vseocompdf INTO TABLE lt_components
      WHERE clsname = is_key-clsname
        AND version <> seoc_version_deleted
        AND state = seoc_state_implemented
        AND alias = seox_false ORDER BY clsname cmpname version.

    IF lt_components IS NOT INITIAL.
      SELECT SINGLE masterlang FROM tadir INTO lv_lang
        WHERE pgmid = 'R3TR' AND ( object = 'CLAS' OR object = 'INTF' )
          AND obj_name = is_key-clsname.                "#EC CI_GENBUFF
      IF sy-subrc <> 0.
        lv_lang = sy-langu.
      ENDIF.

      LOOP AT lt_components ASSIGNING <ls_component>.
        READ TABLE lt_descriptions TRANSPORTING NO FIELDS WITH KEY
          clsname = is_key-clsname
          cmpname = <ls_component>-cmpname.
        IF sy-subrc <> 0.
          ls_description-clsname = is_key-clsname.
          ls_description-cmpname = <ls_component>-cmpname.
          ls_description-langu  = lv_lang.
          ls_description-descript = space.
          APPEND ls_description TO lt_descriptions.
        ENDIF.
      ENDLOOP.
    ENDIF.

    DELETE FROM seocompotx WHERE clsname = is_key-clsname. "#EC CI_SUBRC
    INSERT seocompotx FROM TABLE lt_descriptions.         "#EC CI_SUBRC
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~update_descriptions_subco.
    DATA lt_descriptions  LIKE it_descriptions.
    DATA lt_subcomponents TYPE seo_subcomponents.
    DATA ls_description   LIKE LINE OF it_descriptions.
    DATA lv_lang          TYPE tadir-masterlang.

    FIELD-SYMBOLS <ls_description> LIKE LINE OF it_descriptions.
    FIELD-SYMBOLS <ls_subcomponent> TYPE vseosubcdf.

    lt_descriptions = it_descriptions.
    LOOP AT lt_descriptions ASSIGNING <ls_description>.
      <ls_description>-clsname = is_key-clsname.
    ENDLOOP.

    " make sure to not damage VSEO* views by deleting texts of all subcomponents - an empty text must be kept!!
    SELECT * FROM vseosubcdf INTO TABLE lt_subcomponents
      WHERE clsname = is_key-clsname
        AND version <> seoc_version_deleted ORDER BY clsname cmpname sconame version.

    IF lt_subcomponents IS NOT INITIAL.
      SELECT SINGLE masterlang FROM tadir INTO lv_lang
        WHERE pgmid = 'R3TR' AND ( object = 'CLAS' OR object = 'INTF' )
          AND obj_name = is_key-clsname.                "#EC CI_GENBUFF
      IF sy-subrc <> 0.
        lv_lang = sy-langu.
      ENDIF.

      LOOP AT lt_subcomponents ASSIGNING <ls_subcomponent>.
        READ TABLE lt_descriptions TRANSPORTING NO FIELDS WITH KEY
          clsname = is_key-clsname
          cmpname = <ls_subcomponent>-cmpname
          sconame = <ls_subcomponent>-sconame.
        IF sy-subrc <> 0.
          ls_description-clsname = is_key-clsname.
          ls_description-cmpname = <ls_subcomponent>-cmpname.
          ls_description-sconame = <ls_subcomponent>-sconame.
          ls_description-langu  = lv_lang.
          ls_description-descript = space.
          APPEND ls_description TO lt_descriptions.
        ENDIF.
      ENDLOOP.
    ENDIF.

    DELETE FROM seosubcotx WHERE clsname = is_key-clsname. "#EC CI_SUBRC
    INSERT seosubcotx FROM TABLE lt_descriptions.         "#EC CI_SUBRC
  ENDMETHOD.
ENDCLASS.
