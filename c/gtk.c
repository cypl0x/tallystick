/* GTK 4 and the layer shell, as far as a panel needs them, for Lean.

   Every widget handed to Lean is an external object holding one reference; Lean's collector
   drops it. Lean closures given to GTK as signal handlers are owned by the connection and
   released with it. Everything here runs on the thread that entered the main loop from Lean's
   `main`, so no Lean thread set-up is needed. */
#include <gtk/gtk.h>
#include <gtk4-layer-shell.h>
#include <lean/lean.h>

#define UNIT lean_io_result_mk_ok(lean_box(0))
#define BOOL(b) lean_io_result_mk_ok(lean_box((b) ? 1 : 0))

/* ---- objects ---- */

static lean_external_class *object_class = NULL;

static void object_finalize(void *p) {
  if (p) g_object_unref(p);
}
static void object_foreach(void *p, b_lean_obj_arg f) {
  (void)p;
  (void)f;
}

/* Takes its own reference; a floating one is sunk. */
static lean_obj_res wrap(gpointer obj) {
  if (!object_class) object_class = lean_register_external_class(object_finalize, object_foreach);
  g_object_ref_sink(obj);
  return lean_alloc_external(object_class, obj);
}

#define W(o) ((GtkWidget *)lean_get_external_data(o))

/* ---- closures ---- */

static void report(lean_object *r) {
  if (!lean_io_result_is_ok(r)) lean_io_result_show_error(r);
  lean_dec(r);
}

/* Runs `cb : IO Unit`. Applying consumes a reference, so one is added first. */
static void call0(lean_object *cb) {
  lean_inc(cb);
  report(lean_apply_1(cb, lean_io_mk_world()));
}

/* Runs `cb : IO Bool`. */
static gboolean call0_bool(lean_object *cb) {
  lean_inc(cb);
  lean_object *r = lean_apply_1(cb, lean_io_mk_world());
  gboolean v = FALSE;
  if (lean_io_result_is_ok(r)) v = lean_unbox(lean_io_result_get_value(r)) != 0;
  else lean_io_result_show_error(r);
  lean_dec(r);
  return v;
}

static void drop_closure(gpointer data, GClosure *closure) {
  (void)closure;
  lean_dec((lean_object *)data);
}
static void drop_data(gpointer data) { lean_dec((lean_object *)data); }

static void on_void(gpointer instance, gpointer data) {
  (void)instance;
  call0(data);
}

/* ---- the application ---- */

static GtkApplication *the_app = NULL;

typedef struct {
  lean_object *startup;
  lean_object *activate;
  lean_object *names; /* Array String */
} AppData;

static void on_action(GSimpleAction *action, GVariant *param, gpointer data) {
  (void)action;
  (void)param;
  call0(data);
}

static void on_startup(GApplication *app, gpointer data) {
  AppData *d = data;
  g_application_hold(app); /* alive while the panel is hidden */
  call0(d->startup);
}

static void on_activate(GApplication *app, gpointer data) {
  (void)app;
  call0(((AppData *)data)->activate);
}

/* Runs in the process that was started, before it knows whether another one is running.
   An option naming an action is sent to the running panel if there is one. */
static int on_local_options(GApplication *app, GVariantDict *opts, gpointer data) {
  AppData *d = data;
  const char *action = NULL;
  size_t n = lean_array_size(d->names);
  for (size_t i = 0; i < n && !action; i++) {
    const char *name = lean_string_cstr(lean_array_get_core(d->names, i));
    if (g_variant_dict_contains(opts, name)) action = name;
  }
  if (!action) return -1;
  GError *err = NULL;
  if (!g_application_register(app, NULL, &err)) {
    g_printerr("tallystick: %s\n", err->message);
    g_clear_error(&err);
    return 1;
  }
  if (g_application_get_is_remote(app)) {
    g_action_group_activate_action(G_ACTION_GROUP(app), action, NULL);
    GDBusConnection *bus = g_application_get_dbus_connection(app);
    if (bus) g_dbus_connection_flush_sync(bus, NULL, NULL);
    return 0;
  }
  /* Nothing is running: asking it to go away is done already; anything else starts it. */
  if (g_str_equal(action, "quit") || g_str_equal(action, "hide")) return 0;
  return -1;
}

/* run (appId : @& String) (unique : Bool) (args : @& Array String) (startup activate : IO Unit)
       (names : Array String) (actions : @& Array (IO Unit)) : IO UInt32 */
LEAN_EXPORT lean_obj_res tally_gtk_run(b_lean_obj_arg app_id, uint8_t unique, b_lean_obj_arg args,
                                       lean_obj_arg startup, lean_obj_arg activate,
                                       lean_obj_arg names, b_lean_obj_arg actions) {
  GApplicationFlags flags = unique ? G_APPLICATION_DEFAULT_FLAGS : G_APPLICATION_NON_UNIQUE;
  the_app = gtk_application_new(lean_string_cstr(app_id), flags);
  AppData *d = g_new0(AppData, 1);
  d->startup = startup;
  d->activate = activate;
  d->names = names;

  size_t n = lean_array_size(names);
  GOptionEntry *entries = g_new0(GOptionEntry, n + 1);
  for (size_t i = 0; i < n; i++) {
    const char *name = lean_string_cstr(lean_array_get_core(names, i));
    lean_object *cb = lean_array_get_core(actions, i);
    lean_inc(cb);
    GSimpleAction *action = g_simple_action_new(name, NULL);
    g_signal_connect_data(action, "activate", G_CALLBACK(on_action), cb, drop_closure, 0);
    g_action_map_add_action(G_ACTION_MAP(the_app), G_ACTION(action));
    g_object_unref(action);
    entries[i].long_name = name;
    entries[i].arg = G_OPTION_ARG_NONE;
    entries[i].description = "Ask the running panel to do this";
  }
  g_application_add_main_option_entries(G_APPLICATION(the_app), entries);
  g_signal_connect(the_app, "handle-local-options", G_CALLBACK(on_local_options), d);
  g_signal_connect(the_app, "startup", G_CALLBACK(on_startup), d);
  g_signal_connect(the_app, "activate", G_CALLBACK(on_activate), d);

  size_t argc = lean_array_size(args);
  char **argv = g_new0(char *, argc + 2);
  argv[0] = g_strdup("tallystick");
  for (size_t i = 0; i < argc; i++) argv[i + 1] = g_strdup(lean_string_cstr(lean_array_get_core(args, i)));
  int status = g_application_run(G_APPLICATION(the_app), (int)argc + 1, argv);
  g_strfreev(argv);
  g_free(entries);
  return lean_io_result_mk_ok(lean_box_uint32((uint32_t)status));
}

LEAN_EXPORT lean_obj_res tally_gtk_quit(void) {
  if (the_app) g_application_quit(G_APPLICATION(the_app));
  return UNIT;
}

/* ---- windows ---- */

LEAN_EXPORT lean_obj_res tally_gtk_window_new(void) {
  if (!the_app)
    return lean_io_result_mk_error(lean_mk_io_user_error(lean_mk_string("no GTK application is running")));
  return lean_io_result_mk_ok(wrap(gtk_application_window_new(the_app)));
}

LEAN_EXPORT lean_obj_res tally_gtk_window_set_child(b_lean_obj_arg w, b_lean_obj_arg child) {
  gtk_window_set_child(GTK_WINDOW(W(w)), W(child));
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_window_set_title(b_lean_obj_arg w, b_lean_obj_arg title) {
  gtk_window_set_title(GTK_WINDOW(W(w)), lean_string_cstr(title));
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_window_set_default_size(b_lean_obj_arg w, uint32_t width, uint32_t height) {
  gtk_window_set_default_size(GTK_WINDOW(W(w)), (int)width, (int)height);
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_window_set_decorated(b_lean_obj_arg w, uint8_t on) {
  gtk_window_set_decorated(GTK_WINDOW(W(w)), on);
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_window_present(b_lean_obj_arg w) {
  gtk_window_present(GTK_WINDOW(W(w)));
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_window_is_active(b_lean_obj_arg w) {
  return BOOL(gtk_window_is_active(GTK_WINDOW(W(w))));
}

static gboolean on_key(GtkEventControllerKey *c, guint keyval, guint keycode, GdkModifierType state, gpointer data) {
  (void)c;
  (void)keycode;
  (void)state;
  lean_object *cb = data;
  lean_inc(cb);
  lean_object *r = lean_apply_2(cb, lean_box_uint32(keyval), lean_io_mk_world());
  gboolean handled = FALSE;
  if (lean_io_result_is_ok(r)) handled = lean_unbox(lean_io_result_get_value(r)) != 0;
  else lean_io_result_show_error(r);
  lean_dec(r);
  return handled;
}

/* onKey (w : @& Widget) (cb : UInt32 → IO Bool) : IO Unit — before any child sees the key. */
LEAN_EXPORT lean_obj_res tally_gtk_on_key(b_lean_obj_arg w, lean_obj_arg cb) {
  GtkEventController *c = gtk_event_controller_key_new();
  gtk_event_controller_set_propagation_phase(c, GTK_PHASE_CAPTURE);
  g_signal_connect_data(c, "key-pressed", G_CALLBACK(on_key), cb, drop_closure, 0);
  gtk_widget_add_controller(W(w), c);
  return UNIT;
}

static void on_active(GObject *obj, GParamSpec *pspec, gpointer data) {
  (void)pspec;
  lean_object *cb = data;
  lean_inc(cb);
  report(lean_apply_2(cb, lean_box(gtk_window_is_active(GTK_WINDOW(obj)) ? 1 : 0), lean_io_mk_world()));
}

/* onActive (w : @& Widget) (cb : Bool → IO Unit) : IO Unit — keyboard focus came or went. */
LEAN_EXPORT lean_obj_res tally_gtk_on_active(b_lean_obj_arg w, lean_obj_arg cb) {
  g_signal_connect_data(W(w), "notify::is-active", G_CALLBACK(on_active), cb, drop_closure, 0);
  return UNIT;
}

/* ---- the layer shell ---- */

LEAN_EXPORT lean_obj_res tally_gtk_layer_supported(void) { return BOOL(gtk_layer_is_supported()); }

/* layerInit (w) (namespace) (overlay : Bool) (keyboard : UInt8) */
LEAN_EXPORT lean_obj_res tally_gtk_layer_init(b_lean_obj_arg w, b_lean_obj_arg name_space, uint8_t overlay, uint8_t keyboard) {
  GtkWindow *win = GTK_WINDOW(W(w));
  gtk_layer_init_for_window(win);
  gtk_layer_set_namespace(win, lean_string_cstr(name_space));
  gtk_layer_set_layer(win, overlay ? GTK_LAYER_SHELL_LAYER_OVERLAY : GTK_LAYER_SHELL_LAYER_TOP);
  gtk_layer_set_keyboard_mode(win, keyboard == 0   ? GTK_LAYER_SHELL_KEYBOARD_MODE_NONE
                                   : keyboard == 1 ? GTK_LAYER_SHELL_KEYBOARD_MODE_ON_DEMAND
                                                   : GTK_LAYER_SHELL_KEYBOARD_MODE_EXCLUSIVE);
  return UNIT;
}

/* Edges: 0 left, 1 right, 2 top, 3 bottom, as the layer shell numbers them. */
LEAN_EXPORT lean_obj_res tally_gtk_layer_anchor(b_lean_obj_arg w, uint8_t edge, uint8_t on) {
  gtk_layer_set_anchor(GTK_WINDOW(W(w)), (GtkLayerShellEdge)edge, on);
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_layer_margin(b_lean_obj_arg w, uint8_t edge, uint32_t margin) {
  gtk_layer_set_margin(GTK_WINDOW(W(w)), (GtkLayerShellEdge)edge, (int)margin);
  return UNIT;
}

/* ---- widgets ---- */

LEAN_EXPORT lean_obj_res tally_gtk_box_new(uint8_t vertical, uint32_t spacing) {
  return lean_io_result_mk_ok(
      wrap(gtk_box_new(vertical ? GTK_ORIENTATION_VERTICAL : GTK_ORIENTATION_HORIZONTAL, (int)spacing)));
}
LEAN_EXPORT lean_obj_res tally_gtk_box_append(b_lean_obj_arg box, b_lean_obj_arg child) {
  gtk_box_append(GTK_BOX(W(box)), W(child));
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_box_set_homogeneous(b_lean_obj_arg box, uint8_t on) {
  gtk_box_set_homogeneous(GTK_BOX(W(box)), on);
  return UNIT;
}
/* Removes every child. */
LEAN_EXPORT lean_obj_res tally_gtk_box_clear(b_lean_obj_arg box) {
  GtkWidget *child;
  while ((child = gtk_widget_get_first_child(W(box)))) gtk_box_remove(GTK_BOX(W(box)), child);
  return UNIT;
}

LEAN_EXPORT lean_obj_res tally_gtk_label_new(b_lean_obj_arg text) {
  GtkWidget *l = gtk_label_new(lean_string_cstr(text));
  gtk_label_set_xalign(GTK_LABEL(l), 0.0f);
  return lean_io_result_mk_ok(wrap(l));
}
LEAN_EXPORT lean_obj_res tally_gtk_label_set_text(b_lean_obj_arg l, b_lean_obj_arg text) {
  gtk_label_set_text(GTK_LABEL(W(l)), lean_string_cstr(text));
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_label_set_xalign(b_lean_obj_arg l, double x) {
  gtk_label_set_xalign(GTK_LABEL(W(l)), (float)x);
  return UNIT;
}
/* Too long a text ends in an ellipsis instead of widening the panel. */
LEAN_EXPORT lean_obj_res tally_gtk_label_set_ellipsize(b_lean_obj_arg l, uint8_t on) {
  gtk_label_set_ellipsize(GTK_LABEL(W(l)), on ? PANGO_ELLIPSIZE_END : PANGO_ELLIPSIZE_NONE);
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_label_set_wrap(b_lean_obj_arg l, uint8_t on) {
  gtk_label_set_wrap(GTK_LABEL(W(l)), on);
  gtk_label_set_wrap_mode(GTK_LABEL(W(l)), PANGO_WRAP_WORD_CHAR);
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_label_set_width_chars(b_lean_obj_arg l, uint32_t n) {
  gtk_label_set_width_chars(GTK_LABEL(W(l)), (int)n);
  return UNIT;
}

/* A meter from 0 to 1, without the colour classes GTK adds at a quarter and three quarters. */
LEAN_EXPORT lean_obj_res tally_gtk_meter_new(double value) {
  GtkWidget *bar = gtk_level_bar_new_for_interval(0.0, 1.0);
  gtk_level_bar_remove_offset_value(GTK_LEVEL_BAR(bar), GTK_LEVEL_BAR_OFFSET_LOW);
  gtk_level_bar_remove_offset_value(GTK_LEVEL_BAR(bar), GTK_LEVEL_BAR_OFFSET_HIGH);
  gtk_level_bar_remove_offset_value(GTK_LEVEL_BAR(bar), GTK_LEVEL_BAR_OFFSET_FULL);
  gtk_level_bar_set_value(GTK_LEVEL_BAR(bar), CLAMP(value, 0.0, 1.0));
  return lean_io_result_mk_ok(wrap(bar));
}

LEAN_EXPORT lean_obj_res tally_gtk_button_new(b_lean_obj_arg label, lean_obj_arg cb) {
  GtkWidget *b = gtk_button_new_with_label(lean_string_cstr(label));
  g_signal_connect_data(b, "clicked", G_CALLBACK(on_void), cb, drop_closure, 0);
  return lean_io_result_mk_ok(wrap(b));
}

LEAN_EXPORT lean_obj_res tally_gtk_separator_new(void) {
  return lean_io_result_mk_ok(wrap(gtk_separator_new(GTK_ORIENTATION_HORIZONTAL)));
}

/* A widget with others laid over it. */
LEAN_EXPORT lean_obj_res tally_gtk_overlay_new(b_lean_obj_arg child, b_lean_obj_arg over) {
  GtkWidget *o = gtk_overlay_new();
  gtk_overlay_set_child(GTK_OVERLAY(o), W(child));
  gtk_overlay_add_overlay(GTK_OVERLAY(o), W(over));
  gtk_overlay_set_measure_overlay(GTK_OVERLAY(o), W(over), TRUE);
  return lean_io_result_mk_ok(wrap(o));
}

/* A scrolling view that grows with its content up to `max_height`. */
LEAN_EXPORT lean_obj_res tally_gtk_scrolled_new(b_lean_obj_arg child, uint32_t max_height) {
  GtkWidget *s = gtk_scrolled_window_new();
  gtk_scrolled_window_set_policy(GTK_SCROLLED_WINDOW(s), GTK_POLICY_NEVER, GTK_POLICY_AUTOMATIC);
  gtk_scrolled_window_set_propagate_natural_height(GTK_SCROLLED_WINDOW(s), TRUE);
  gtk_scrolled_window_set_max_content_height(GTK_SCROLLED_WINDOW(s), (int)max_height);
  gtk_scrolled_window_set_child(GTK_SCROLLED_WINDOW(s), W(child));
  return lean_io_result_mk_ok(wrap(s));
}

LEAN_EXPORT lean_obj_res tally_gtk_add_class(b_lean_obj_arg w, b_lean_obj_arg name) {
  gtk_widget_add_css_class(W(w), lean_string_cstr(name));
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_remove_class(b_lean_obj_arg w, b_lean_obj_arg name) {
  gtk_widget_remove_css_class(W(w), lean_string_cstr(name));
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_set_hexpand(b_lean_obj_arg w, uint8_t on) {
  gtk_widget_set_hexpand(W(w), on);
  return UNIT;
}
/* 0 fill, 1 start, 2 end, 3 centre. */
static GtkAlign align_of(uint8_t a) {
  return a == 1 ? GTK_ALIGN_START : a == 2 ? GTK_ALIGN_END : a == 3 ? GTK_ALIGN_CENTER : GTK_ALIGN_FILL;
}
LEAN_EXPORT lean_obj_res tally_gtk_set_halign(b_lean_obj_arg w, uint8_t a) {
  gtk_widget_set_halign(W(w), align_of(a));
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_set_valign(b_lean_obj_arg w, uint8_t a) {
  gtk_widget_set_valign(W(w), align_of(a));
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_set_size_request(b_lean_obj_arg w, int32_t width, int32_t height) {
  gtk_widget_set_size_request(W(w), width, height);
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_set_tooltip(b_lean_obj_arg w, b_lean_obj_arg text) {
  const char *t = lean_string_cstr(text);
  gtk_widget_set_tooltip_text(W(w), *t ? t : NULL);
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_set_visible(b_lean_obj_arg w, uint8_t on) {
  gtk_widget_set_visible(W(w), on);
  return UNIT;
}
LEAN_EXPORT lean_obj_res tally_gtk_get_visible(b_lean_obj_arg w) { return BOOL(gtk_widget_get_visible(W(w))); }
LEAN_EXPORT lean_obj_res tally_gtk_set_can_focus(b_lean_obj_arg w, uint8_t on) {
  gtk_widget_set_focusable(W(w), on);
  return UNIT;
}

/* ---- clicks beside a widget ---- */

typedef struct {
  GtkWidget *inner;
  lean_object *cb;
} Outside;

static void on_outside_pressed(GtkGestureClick *g, int n_press, double x, double y, gpointer data) {
  (void)n_press;
  Outside *o = data;
  GtkWidget *outer = gtk_event_controller_get_widget(GTK_EVENT_CONTROLLER(g));
  GtkWidget *hit = gtk_widget_pick(outer, x, y, GTK_PICK_DEFAULT);
  if (hit && (hit == o->inner || gtk_widget_is_ancestor(hit, o->inner))) return;
  call0(o->cb);
}

static void drop_outside(gpointer data, GClosure *closure) {
  (void)closure;
  Outside *o = data;
  lean_dec(o->cb);
  g_object_unref(o->inner);
  g_free(o);
}

/* onClickOutside (outer inner : @& Widget) (cb : IO Unit) : IO Unit — a press of any button on
   `outer` that is not on `inner` or something in it. */
LEAN_EXPORT lean_obj_res tally_gtk_on_click_outside(b_lean_obj_arg outer, b_lean_obj_arg inner, lean_obj_arg cb) {
  Outside *o = g_new0(Outside, 1);
  o->inner = g_object_ref(W(inner));
  o->cb = cb;
  GtkGesture *g = gtk_gesture_click_new();
  gtk_gesture_single_set_button(GTK_GESTURE_SINGLE(g), 0);
  g_signal_connect_data(g, "pressed", G_CALLBACK(on_outside_pressed), o, drop_outside, 0);
  gtk_widget_add_controller(W(outer), GTK_EVENT_CONTROLLER(g));
  return UNIT;
}

/* ---- style ---- */

/* loadCss (css : @& String) (user : Bool): for every window of the display. A sheet loaded as
   the user's wins over one loaded as the application's. */
LEAN_EXPORT lean_obj_res tally_gtk_load_css(b_lean_obj_arg css, uint8_t user) {
  GdkDisplay *display = gdk_display_get_default();
  if (!display) return UNIT;
  GtkCssProvider *p = gtk_css_provider_new();
  gtk_css_provider_load_from_string(p, lean_string_cstr(css));
  gtk_style_context_add_provider_for_display(
      display, GTK_STYLE_PROVIDER(p),
      user ? GTK_STYLE_PROVIDER_PRIORITY_USER : GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
  g_object_unref(p);
  return UNIT;
}

/* ---- time and files ---- */

static gboolean on_source(gpointer data) { return call0_bool(data) ? G_SOURCE_CONTINUE : G_SOURCE_REMOVE; }

/* every (ms : UInt32) (cb : IO Bool) : IO Unit — until `cb` answers false. */
LEAN_EXPORT lean_obj_res tally_gtk_every(uint32_t ms, lean_obj_arg cb) {
  g_timeout_add_full(G_PRIORITY_DEFAULT, ms, on_source, cb, drop_data);
  return UNIT;
}

static void on_changed(GFileMonitor *m, GFile *f, GFile *other, GFileMonitorEvent event, gpointer data) {
  (void)m;
  (void)f;
  (void)other;
  /* A file renamed into place, or written and closed. */
  if (event == G_FILE_MONITOR_EVENT_CHANGES_DONE_HINT || event == G_FILE_MONITOR_EVENT_CREATED ||
      event == G_FILE_MONITOR_EVENT_RENAMED || event == G_FILE_MONITOR_EVENT_MOVED_IN ||
      event == G_FILE_MONITOR_EVENT_DELETED)
    call0(data);
}

/* watchDir (path : @& String) (cb : IO Unit) : IO Unit — for as long as the program runs. */
LEAN_EXPORT lean_obj_res tally_gtk_watch_dir(b_lean_obj_arg path, lean_obj_arg cb) {
  GFile *dir = g_file_new_for_path(lean_string_cstr(path));
  GFileMonitor *m = g_file_monitor_directory(dir, G_FILE_MONITOR_WATCH_MOVES, NULL, NULL);
  g_object_unref(dir);
  if (m) g_signal_connect_data(m, "changed", G_CALLBACK(on_changed), cb, drop_closure, 0);
  else lean_dec(cb);
  /* The monitor is kept for good: watching ends with the program. */
  return UNIT;
}

/* ---- pictures ---- */

/* savePng (w : @& Widget) (path : @& String) (scale : Float) : IO Bool — the widget as it was
   last drawn, `scale` picture pixels to each of its own. It has to be on a window that has been
   shown and drawn at least once. Drawn again at the larger size, not stretched. */
LEAN_EXPORT lean_obj_res tally_gtk_save_png(b_lean_obj_arg w, b_lean_obj_arg path, double scale) {
  GtkWidget *widget = W(w);
  GtkNative *native = gtk_widget_get_native(widget);
  if (!native) return BOOL(FALSE);
  if (!(scale >= 0.25 && scale <= 8.0)) scale = 1.0;
  GdkPaintable *p = gtk_widget_paintable_new(widget);
  int width = gdk_paintable_get_intrinsic_width(p), height = gdk_paintable_get_intrinsic_height(p);
  GtkSnapshot *s = gtk_snapshot_new();
  gtk_snapshot_scale(s, (float)scale, (float)scale);
  gdk_paintable_snapshot(p, s, width, height);
  GskRenderNode *node = gtk_snapshot_free_to_node(s);
  g_object_unref(p);
  if (!node) return BOOL(FALSE);
  GdkTexture *t = gsk_renderer_render_texture(
      gtk_native_get_renderer(native), node,
      &GRAPHENE_RECT_INIT(0, 0, (float)(width * scale), (float)(height * scale)));
  gsk_render_node_unref(node);
  gboolean ok = t && gdk_texture_save_to_png(t, lean_string_cstr(path));
  if (t) g_object_unref(t);
  return BOOL(ok);
}
