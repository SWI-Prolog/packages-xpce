################
# C sources
################

set(ADT_SRC	area.c atable.c attribute.c bool.c chain.c chaintable.c
		constant.c date.c dict.c dictitem.c hashtable.c number.c
		point.c real.c region.c sheet.c size.c tuple.c vector.c)

set(ARI_SRC	equation.c expression.c)

set(EVT_SRC	clickgesture.c conngesture.c event.c
		eventnode.c eventtree.c gesture.c handler.c
		handlergroup.c inputdevice.c modifier.c movegesture.c
		mvolgesture.c popupgesture.c recogniser.c
		resizegesture.c rzolgesture.c edittextgest.c
		browserselgesture.c resizetabslice.c)

set(GNU_SRC	getdate.c)

set(GRA_SRC	arc.c arrow.c bitmap.c box.c circle.c colour.c gradient.c
		connection.c coords.c cursor.c device.c ellipse.c
		figure.c font.c format.c graphical.c handle.c image.c
		joint.c line.c link.c listbrowser.c node.c path.c pathseg.c strokestyle.c markuptext.c canvas.c
		scrollbar.c text.c transform.c tree.c visual.c
		pixmap.c elevation.c shadow.c pen.c bezier.c hsv.c
		sound.c camera.c animation.c sdlgraphics.c video.c)

set(ITF_SRC	host.c interface.c asfile.c console.c
		stub.c iostream.c srcsink.c rc.c hostdata.c)

set(KER_SRC	alloc.c assoc.c behaviour.c class.c conversion.c
		debug.c declarations.c error.c gc.c thread.c
		getmethod.c glob.c global.c goodies.c passing.c
		method.c name.c object.c programobject.c save.c
		self.c sendmethod.c srclocation.c timer.c
		trace.c type.c variable.c classvar.c inline.c)

set(MEN_SRC	button.c dialogitem.c label.c menu.c menubar.c
		menuitem.c popup.c slider.c textitem.c tab.c diagroup.c
		tabstack.c labelbox.c intitem.c boolitem.c trayicon.c)

set(FMT_SRC	layoutmgr.c layoutitf.c
		table.c tabcell.c tabslice.c)

set(BOX_SRC	boxes.c hbox.c tbox.c parbox.c grbox.c rubber.c
		lbox.c)

set(MSG_SRC	and.c assign.c binding.c block.c code.c create.c
		equal.c function.c if.c message.c nonequal.c
		not.c obtain.c or.c progn.c quote.c var.c when.c while.c
		nameref.c)

set(PRG_SRC	operator.c parser.c tokeniser.c)

set(REL_SRC	constraint.c hyper.c identity.c relation.c
		spatial.c)

set(RGX_SRC	regcompW.c regexecW.c
		regfree.c regerror.c)

set(TXT_SRC	annotation.c chararray.c editor.c fragment.c keybinding.c markup.c
		regex.c str.c string.c style.c syntax.c
		textbuffer.c textcursor.c textimage.c
		textmargin.c undo.c terminal.c
		utf8.c i18n.c)

set(UNX_SRC	directory.c file.c process.c socket.c stream.c)

set(WIN_SRC	browser.c decorate.c dialog.c display.c
		displaymgr.c frame.c picture.c
		tile.c view.c window.c application.c sdlwin.c)

set(SDL_SRC	sdl.c sdldisplay.c sdlfont.c sdlmenu.c sdlwindow.c
		sdlcolour.c sdldraw.c sdlframe.c sdlstream.c sdlinput.c
		sdlcursor.c  sdlevent.c    sdlimage.c  sdltimer.c
		sdlgamepad.c sdlaudio.c sdlcamera.c sdltray.c sdltexture.c
		sdlmenubar.c sdlvideo.c)
if(HAVE_VIDEO_FFMPEG)
  list(APPEND SDL_SRC vid_ffmpeg.c)
elseif(HAVE_VIDEO_MF)
  list(APPEND SDL_SRC vid_mf.c)
elseif(HAVE_VIDEO_AVF)
  list(APPEND SDL_SRC vid_avf.m)
endif()
if(APPLE)
  # The Cocoa halves of the native menu bar and the system colours.
  # They must be separate translation units: in Objective-C `Class' is
  # a builtin type, so XPCE's `typedef struct class * Class' would be
  # silently ignored.
  list(APPEND SDL_SRC sdlnsmenu.m sdlnscolour.m)
elseif(NOT WIN32)
  # System colours from the KDE colour scheme and for GNOME
  list(APPEND SDL_SRC sdlkdecolour.c sdlgnomecolour.c)
endif()
if(WIN32)
  set(MSW_SRC	mswin.c msprocess.c msuxnt.c mscolour.c)
else()
  set(MSW_SRC)
endif()

set(XPCE_SUBDIRS adt ari evt gnu gra itf ker men fmt box msg prg rel rgx
		 txt unx win img sdl)
if(WIN32)
  list(APPEND XPCE_SUBDIRS msw)
endif()

set(XPCE_SOURCES)
foreach(d ${XPCE_SUBDIRS})
  string(TOUPPER ${d} ud)
  prepend(${ud}_SRC src/${d} ${${ud}_SRC})
  set(XPCE_SOURCES ${XPCE_SOURCES} ${${ud}_SRC})
endforeach()

################
# SWI-Prolog interface

set(SWIPL_SRC interface.c pcecall.c)
prepend(SWIPL_SRC swipl/ ${SWIPL_SRC})

set(HOST_INTERFACE_SOURCES ${SWIPL_SRC})

################
# Prolog libraries
################

set(XPCE_DATA_DIRS
    prolog/boot

    prolog/lib prolog/lib/compatibility prolog/lib/dialog prolog/lib/doc
    prolog/lib/draw prolog/lib/emacs prolog/lib/english
    prolog/lib/man prolog/lib/math prolog/lib/plot prolog/lib/swi
    prolog/lib/trace prolog/lib/trace/icons
    prolog/lib/xref prolog/lib/dialog/bitmaps prolog/lib/doc/icons

    prolog/contrib
    prolog/contrib/rubik

    prolog/demo

    bitmaps bitmaps/16x16 bitmaps/32x32 bitmaps/tool
    bitmaps/ide/threads bitmaps/ide/tools bitmaps/ide/lsp bitmaps/ide/xref
    bitmaps/logo

    appl-help

    man man/faq)

set(XPCE_DATA_prolog_boot pce_autoload.pl pce_editor.pl pce_error.pl
    pce_expand.pl pce_expansion.pl pce_global.pl pce_goal_expansion.pl
    pce_keybinding.pl pce_pl.pl pce_portray.pl pce_principal.pl
    pce_realise.pl)

set(XPCE_DATA_prolog_lib area.pl autowin.pl dragdict.pl dragdrop.pl
    draw_extend.pl edit_dialog.pl emacs_extend.pl emacs_tags.pl file_item.pl
    find_file_dialog.pl find_file.pl getpass.pl gui_tracer.pl
    help_message.pl http_client.pl hyper.pl imageops.pl isocomp.pl
    keybinding.pl make_dialog.pl MKINDEX.pl open_document.pl Overview pan_zoom.pl
    password_item.pl pce_arm.pl pce_arrow_item.pl pce_class_index.pl
    pce_class_variable_editor.pl pce_colour_editor.pl pce_cursor_item.pl
    pce_style_item.pl pce_preferences.pl pce_theme_editor.pl
    pce_theme_file.pl pce_theme_samples.pl
    pce_colour_item.pl pce_configeditor.pl pce_config.pl pce_cxx_headers.pl
    pce_debug.pl pce_dispatch.pl pce_drop_target.pl
    pcedraw.pl pce_editable_text.pl
    pce_emacs.pl pce_float_item.pl pce_font_item.pl pce_grapher.pl
    pce_graphical_browser.pl pce_helper.pl pce_help_file.pl pce_history.pl
    pce_filter_item.pl pce_icon_button.pl pce_pin_button.pl
    overlay_toolbar.pl
    pce_identifier_item.pl pce_image_browser.pl pce_image_item.pl
    pce_image.pl pce_main.pl pce_manual.pl pce_meta.pl pce_html_manual.pl
    pce_class_doc.pl pldoc_xpce.pl
    pce_objects.pl pce.pl pce_progress.pl pane_frame.pl pane_layouts.pl
    log_store.pl pce_labelled_group.pl
    pce_prolog_xref.pl pce_prompter.pl pce_regex_compat.pl pce_renew.pl
    pce_report.pl pce_require.pl pce_select_set_item.pl pce_theme.pl
    pce_server.pl pce_set_item.pl pce_shell.pl pce_style_item.pl
    pce_symbol_picker.pl
    pce_tagged_connection.pl pce_template.pl pce_tick_box.pl pce_toc.pl
    pce_type.pl pce_unclip.pl pce_util.pl pce_video.pl pce_xref.pl
    persistent_frame.pl
    portray_object.pl print_graphics.pl
    prolog_predicate_item.pl prolog_predicate.pl qrecompile.pl
    scaledbitmap.pl scan_arguments.pl splash_screen.pl
    stayup_popup.pl swi_compatibility.pl swi_edit.pl
    swi_hooks.pl swi_ide.pl swi_preferences.pl tab_frame.pl
    tabbed_window.pl tabular.pl
    toc_filesystem.pl toolbar.pl url_image.pl pce_openframes.pl
    pce_backcomp.pl xdot.pl graphviz_term.pl focus_graph.pl graphviz_graph.pl
    graphviz_layout.pl)
if(EPILOG)
    list(APPEND XPCE_DATA_prolog_lib epilog.pl epilog_query.pl epilog_safe.pl)
endif()

if(NOT WIN32)
  list(APPEND XPCE_DATA_prolog_lib Xserver.pl)
endif()

set(XPCE_DATA_prolog_lib_compatibility event_speak.pl frozen.pl
    global.pl resource.pl send.pl)

set(XPCE_DATA_prolog_lib_doc browser.pl emit.pl form.pl html.pl
    layout.pl load.pl objects.pl README sp_errors.pl t2.pl table.pl test.pl
    url_fetch.pl util.pl vfont.pl window.pl xml_browse.pl xml_hierarchy.pl)

set(XPCE_DATA_prolog_lib_doc_icons back.png forward.png reload.png
    source.png)

set(XPCE_DATA_prolog_lib_dialog attribute.pl behaviour.pl dialog.pl
    generate.pl image_item.pl label.pl layout.pl load.pl menuitem.pl
    meta.pl pretty_print.pl proto.pl README util.pl)

set(XPCE_DATA_prolog_lib_dialog_bitmaps button.png choice.png cycle.png
    editor.png image.png label.png reporter.png slider.png text_item.png
    toggle.png)

set(XPCE_DATA_prolog_lib_draw align.pl attribute.pl canvas.pl config.pl draw.pl
    exportpl.pl gesture.pl importpl.pl menu.pl README shapes.pl undo.pl)

set(XPCE_DATA_prolog_lib_emacs annotate_mode.pl application.pl bookmarks.pl
    bookmark_store.pl
    buffer_menu.pl buffer.pl chr_mode.pl c_mode.pl cpp_mode.pl dde_server.pl
    emacs.pl find.pl fundamental_mode.pl gdb.pl grep.pl
    help.pl history.pl hit_list.pl html_mode.pl java_mode.pl xsb_mode.pl
    javascript_mode.pl language_mode.pl latex_mode.pl logtalk_mode.pl
    man_mode.pl outline_mode.pl prolog_mode.pl prompt.pl
    script_mode.pl server.pl sgml_mode.pl shell.pl swi_prolog.pl
    text_mode.pl markdown_mode.pl window.pl yaml_mode.pl cmake_mode.pl
    help_buffer.pl lsp_registry.pl)
if(MULTI_THREADED)
list(APPEND XPCE_DATA_prolog_lib_emacs emacs_chrome_server.pl
     rdf_mode.pl turtle_mode.pl
     lsp_client.pl lsp_diagnostics.pl lsp_highlight.pl lsp_symbol_item.pl)
endif()

set(XPCE_DATA_prolog_lib_english pce_messages.pl)

set(XPCE_DATA_prolog_lib_man behaviour_item.pl classification.pl classmap.pl
    example_summaries.pl group_summaries.pl p_card.pl pce_op.pl p_data.pl
    showevent.pl util.pl
    v_card.pl v_class.pl v_error.pl v_global.pl v_group.pl
    v_hierarchy.pl v_idx.pl v_inherit.pl v_inspector.pl v_instance.pl
    v_manual.pl v_module.pl v_search.pl v_select.pl v_statistics.pl
    v_summary.pl v_tile.pl v_topic.pl v_visual.pl)

set(XPCE_DATA_prolog_lib_math expandmath.pl)

set(XPCE_DATA_prolog_lib_plot axis.pl barchart.pl demo.pl hierarchy_chart.pl
    plotter.pl README)

set(XPCE_DATA_prolog_lib_swi pce_debug_monitor.pl pce_call_graph.pl
    pce_call_graph_legend.pl)
if(MULTI_THREADED)
list(APPEND XPCE_DATA_prolog_lib_swi thread_monitor.pl pce_profile.pl
     pce_memory.pl pce_idg_viewer.pl pce_sdg_viewer.pl table_graph.pl)
endif()

set(XPCE_DATA_prolog_lib_trace browse.pl browse_xref.pl clause.pl
    emacs_debug_modes.pl exceptions.pl goal_text.pl gui.pl pltracer.hlp pprint.pl
    query.pl README recording.pl settings.pl source.pl source_notes.pl stack.pl status.pl
    soft_ellipsis.pl term_markup.pl
    test.pl
    trace.pl util.pl viewterm.pl)

set(XPCE_DATA_prolog_lib_trace_icons break.png breakpoint.png bug.png
    debug.png eyes.png locate.png nostop.png)

# SVG Images (must be merged with above)
list(APPEND XPCE_DATA_prolog_lib_trace_icons
     abort.svg terminal.svg nodebug.svg port_fail.svg stop.svg creep.svg
     interrupt.svg port_call.svg port_redo.svg fail.svg into.svg
     port_except.svg retry.svg finish.svg leap.svg port_exit.svg
     skip.svg trace.svg
     table_exit.svg table_fail.svg table_except.svg table_undefined.svg
     port_undefined.svg residual.svg all_calls.svg key_goals.svg

     butterfly.svg stack_down.svg list.svg nostopspy.svg stack.svg details.svg
     nospy.svg spy.svg stack_up.svg

     builtin.svg dyn.svg grammar.svg pred.svg unrefpred.svg det.svg fact.svg
     meta.svg undefined.svg user.svg dynamic.svg foreign.svg ndet.svg
     undefpred.svg warnpred.svg

     loading.svg plloadedfile.svg export.svg mini-globe.svg
     openmodule.svg import.svg mini-run.svg plfile.svg loadfailed.svg
     module.svg plincludedfile.svg dbgsettings.svg)


set(XPCE_DATA_prolog_lib_xref common.pl mkcommon.pl quintus.pl sicstus.pl)

set(XPCE_DATA_prolog_contrib contrib.pl README)

set(XPCE_DATA_prolog_contrib_rubik maplist.pl README rubikpce.pl rubik.pl)

set(XPCE_DATA_prolog_demo animation_demo.pl beach_ball.png
    arc.pl asteroids.pl camera_demo.pl canvas_demo.pl video_player.pl
    charts.pl chess.pl colour.pl compose.pl constraint.pl cursor.pl
    disk_usage.pl
    demo_buttons.pl demo_gallery.pl dialog_gallery.pl dragdrop_file.pl event_hierarchy.pl
    fontviewer.pl graph.pl hsvcolour.pl imageviewer.pl ispell.pl juggler.pl
    kangaroo.pl opacity.pl paint.pl paths.pl pce_demo.pl particles.pl pong.pl ripples.pl
    sound_demo.pl
    tabframe.pl transform.pl tube_gui.pl tube.pl tube.json xdot_demo.pl
    xdot_demo.dot random_terms_demo.pl)

set(XPCE_DATA_bitmaps bishop.png box.png bullet.png bullseye.png
    busy_bee.png cassette.png chessboard.png chesssquare.png close.png
    concept.png conceptLink.png confirm.png confirm_name.png
    console_tile.png creating.png cross.png cycle.png desktop.png dir.png
    domain.png draw_cconnect.png draw_connect.png draw_edit.png
    draw_line.png draw_path.png draw_proto.png draw_resize.png draw_text.png
    ellipse.png fatleft_arrow.png fatright_arrow.png file.png folder.png
    fragment.png globe.png go.png group.png hand.png happy.png hierarchy.png
    king.png knight.png left_arrow.png line.png link.png linking.png magnify.png
    main_link.png nosticky.png note.png other_link.png pawn.png
    pce16.png pinned.png pin.png printer.png queen.png question.png
    README right_arrow.png rook_64.png rook.png sad.png select.png
    selecting.png slant_left.png slant_right.png sticky.png support.png
    text.png textedit.png thermo.png transcript.png trash.png typing.png
    web.png

    opendir.svg closedir.svg document.svg builtin_classflash.svg
    pin.svg pinned.svg
    builtin_class.svg user_classflash.svg user_class.svg sign_alert.svg
    sign_ok.svg send.svg get.svg ivar.svg classvar.svg
    juggler1.svg juggler2.svg juggler3.svg juggler4.svg pce.svg
    juggler5.svg)


set(XPCE_DATA_bitmaps_16x16 arrow_length.png arrows.png arrow_wing.png
    binocular.png book2.png bookmarks.png cpalette1.png cpalette2.png
    doc.png drawing.png eye.png fatleft_arrow.png
    fatright_arrow.png fillpattern.png font.png graph.png manual.png
    noimg.png note.png pce.png pen.png redo.png saveall.png valign.png
    vcr_fast_forward.png vcr_forward.png)

set(XPCE_DATA_bitmaps_32x32 books.png)

set(XPCE_DATA_bitmaps_ide_lsp
    error.svg warning.svg information.svg hint.svg
    apply-fix.svg apply-tweak.svg dictionary.svg)

set(XPCE_DATA_bitmaps_tool
    pencil.svg edit.svg refresh.svg up.svg help.svg handpoint.svg
    copy.svg distribute.svg open.svg print.svg undo.svg cut.svg
    duplicate.svg paste.svg save.svg trashcan.svg ex_up.svg ex_down.svg
    nav-forward.svg nav-backward.svg user.svg clear-text.svg wipe.svg
    newdir.svg drag-pane.svg close-tab.svg new-tab.svg pipette.svg
    graph-back.svg graph-forward.svg graph-fit.svg graph-zoom-in.svg
    graph-zoom-out.svg graph-summary.svg graph-full.svg graph-recursion.svg
    graph-modules.svg graph-utilities.svg graph-export.svg graph-legend.svg
    graph-find.svg graph-collapse.svg graph-filter.svg)

set(XPCE_DATA_bitmaps_logo
    New_Unicode_logo.svg)

set(XPCE_DATA_bitmaps_ide_xref
    dependencies.svg call_graph.svg file_details.svg header.svg)

set(XPCE_DATA_bitmaps_ide_threads
    thread-exception.svg thread-false.svg thread-running.svg
    thread-exited.svg thread-profiling.svg thread-true.svg)

set(XPCE_DATA_bitmaps_ide_tools
    bookmarks.svg buffers.svg debug_messages.svg debugger.svg editor.svg
    idg.svg keyboard.svg manual.svg memory.svg profiler.svg sdg.svg
    term_viewer.svg variants.svg xref.svg)

set(XPCE_DATA_appl-help customise.hlp dialog.hlp emacs.hlp
    event_monitor.hlp help.hlp pcedraw.hlp pcefaq.hlp plprefs.hlp)

set(XPCE_DATA_man_faq faq.html)

################
# QLF DEPENDENCIES

prepend(XPCE_QLF_pce ../boot/ ${XPCE_DATA_prolog_boot})
set(XPCE_QLF_pce ${XPCE_QLF_pce}
    swi_compatibility.pl english/pce_messages.pl)
set(XPCE_QLF_trace trace/clause.pl trace/util.pl trace/source.pl
    trace/gui.pl trace/settings.pl trace/stack.pl trace/viewterm.pl
    trace/stack.pl)
set(XPCE_QLF_emacs emacs/window.pl emacs/buffer.pl emacs/application.pl
    emacs/buffer_menu.pl emacs/server.pl emacs/history.pl
    emacs/fundamental_mode.pl emacs/language_mode.pl emacs/outline_mode.pl
    emacs/bookmarks.pl emacs/help_buffer.pl)
