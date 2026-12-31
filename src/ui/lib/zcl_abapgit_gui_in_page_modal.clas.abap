CLASS zcl_abapgit_gui_in_page_modal DEFINITION
  PUBLIC
  CREATE PUBLIC.

  PUBLIC SECTION.

    INTERFACES zif_abapgit_gui_renderable.

    "! @parameter iv_side_by_side | In wide windows, show the popup beside the page. See also lockPageBesidePopup in JS
    CLASS-METHODS create
      IMPORTING
        !ii_child        TYPE REF TO zif_abapgit_gui_renderable
        !iv_width        TYPE i OPTIONAL
        !iv_height       TYPE i OPTIONAL
        !iv_side_by_side TYPE abap_bool DEFAULT abap_false
      RETURNING
        VALUE(ro_wrap)   TYPE REF TO zcl_abapgit_gui_in_page_modal
      RAISING
        zcx_abapgit_exception .
    METHODS constructor
      IMPORTING
        !ii_child        TYPE REF TO zif_abapgit_gui_renderable
        !iv_width        TYPE i OPTIONAL
        !iv_height       TYPE i OPTIONAL
        !iv_side_by_side TYPE abap_bool DEFAULT abap_false.

  PROTECTED SECTION.
  PRIVATE SECTION.

    DATA mi_child TYPE REF TO zif_abapgit_gui_renderable.
    DATA mv_side_by_side TYPE abap_bool.

    DATA:
      BEGIN OF ms_attrs,
        width  TYPE i,
        height TYPE i,
      END OF ms_attrs.

ENDCLASS.



CLASS zcl_abapgit_gui_in_page_modal IMPLEMENTATION.


  METHOD constructor.

    ms_attrs-width  = iv_width.
    ms_attrs-height = iv_height.
    mi_child        = ii_child.
    mv_side_by_side = iv_side_by_side.

  ENDMETHOD.


  METHOD create.
    CREATE OBJECT ro_wrap
      EXPORTING
        ii_child        = ii_child
        iv_width        = iv_width
        iv_height       = iv_height
        iv_side_by_side = iv_side_by_side.
  ENDMETHOD.


  METHOD zif_abapgit_gui_renderable~render.

    DATA lo_style TYPE REF TO zcl_abapgit_string_buffer.
    DATA lv_class TYPE string VALUE 'modal'.

    CREATE OBJECT ri_html TYPE zcl_abapgit_html.
    CREATE OBJECT lo_style.

    IF mi_child IS INITIAL.
      RETURN.
    ENDIF.

    IF ms_attrs-width IS NOT INITIAL.
      lo_style->add( |width:{ ms_attrs-width }px;| ).
    ENDIF.
    IF ms_attrs-height IS NOT INITIAL.
      lo_style->add( |height:{ ms_attrs-height }px;| ).
    ENDIF.

    IF mv_side_by_side = abap_true.
      lv_class = lv_class && ' side-by-side'.
    ENDIF.

    ri_html->add( |<div id="modal" class="{ lv_class }" style="{ lo_style->join_w_space_and_flush( ) }">| ).
    ri_html->add( |<div class="modal-guts">| ).
    ri_html->add( mi_child->render( ) ).
    ri_html->add( |</div>| ).
    ri_html->add( |</div>| ).
    ri_html->add( |<div class="modal-overlay"></div>| ).

    " Keep Tab inside the popup
    zcl_abapgit_ui_factory=>get_gui_services( )->get_html_parts( )->add_part(
      iv_collection = zcl_abapgit_gui_component=>c_html_parts-scripts
      ii_part       = zcl_abapgit_html=>create( )->set_title( 'in_page_modal' )->add( 'trapFocus();' ) ).

  ENDMETHOD.
ENDCLASS.
