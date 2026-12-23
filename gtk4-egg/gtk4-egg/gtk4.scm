;;;; gtk4.scm - GTK 4 bindings for CHICKEN Scheme 5
;;;; Version 1.3
;;;;
;;;; 1.3  Added gdk-beep, gdk-keyval-to-unicode, clipboard text, and style
;;;;      sheets that can be replaced and report their errors.  Nothing
;;;;      removed.
;;;; 1.2  File dialogs take an initial-folder: option.
;;;; 1.1  Added popovers, widget parenting, root focus, gesture button,
;;;;      controller propagation phase, base keyval of a key press, widget
;;;;      colour, cairo text extents and dashes, file-dialog filters, file
;;;;      drag-and-drop, drop-down string replacement.  Nothing removed.
;;;;
;;;; Design notes
;;;;  * Objects and widgets are plain CHICKEN pointers (c-pointer); NULL is #f.
;;;;  * Signals use a generic GClosure marshaller, so ANY signal of ANY GObject
;;;;    can be connected; arguments arrive as Scheme values converted from
;;;;    their GValues, and the handler's result becomes the signal's return
;;;;    value (e.g. return #t from "close-request" to keep a window open).
;;;;  * Every GTK call that may emit signals is a foreign-safe-lambda, so
;;;;    Scheme callbacks can never be entered from an unsafe C context.
;;;;  * Destroy notifications never call into Scheme; they queue callback ids
;;;;    in C which are reclaimed lazily from Scheme.
;;;;  * Generic properties: (set-property! obj 'label "x"), (get-property ...),
;;;;    (g-object-new "GtkButton" 'label "x" 'hexpand #t) cover anything not
;;;;    wrapped explicitly.

(module gtk4 *

(import scheme
        (chicken base)
        (chicken foreign)
        (chicken condition)
        (chicken keyword)
        (chicken memory)
        srfi-4)

#>
#include <gtk/gtk.h>
#include <gmodule.h>
#include <string.h>
#include <stdlib.h>

/* Implemented in Scheme via define-external below. */
extern void chicken_gtk4_dispatch(int id, int n, void *params, void *ret);
extern int  chicken_gtk4_source_dispatch(int id);
extern void chicken_gtk4_draw_dispatch(int id, void *area, void *cr, int w, int h);
extern void chicken_gtk4_async_dispatch(int id, void *src, void *res);

/* ---- released callback ids (filled from destroy notifiers) ---- */
static int *cg4_rel = NULL;
static int cg4_nrel = 0, cg4_caprel = 0;

static void cg4_push_release(int id) {
  if (cg4_nrel == cg4_caprel) {
    cg4_caprel = cg4_caprel ? cg4_caprel * 2 : 64;
    cg4_rel = realloc(cg4_rel, sizeof(int) * cg4_caprel);
  }
  cg4_rel[cg4_nrel++] = id;
}
static int cg4_pop_release(void) { return cg4_nrel ? cg4_rel[--cg4_nrel] : -1; }
static void cg4_destroy_notify(gpointer d) { cg4_push_release(GPOINTER_TO_INT(d)); }
static void cg4_closure_finalize(gpointer d, GClosure *c) { (void)c; cg4_push_release(GPOINTER_TO_INT(d)); }

/* ---- signals ---- */
static void cg4_marshal(GClosure *c, GValue *ret, guint n, const GValue *params,
                        gpointer hint, gpointer mdata) {
  (void)hint; (void)mdata;
  chicken_gtk4_dispatch(GPOINTER_TO_INT(c->data), (int)n, (void *)params, (void *)ret);
}

static gulong cg4_signal_connect(void *inst, const char *sig, int id, int after) {
  GClosure *c;
  guint sid; GQuark detail;
  if (!G_IS_OBJECT(inst) ||
      !g_signal_parse_name(sig, G_OBJECT_TYPE(inst), &sid, &detail, TRUE))
    return 0;
  c = g_closure_new_simple(sizeof(GClosure), GINT_TO_POINTER(id));
  g_closure_set_marshal(c, cg4_marshal);
  g_closure_add_finalize_notifier(c, GINT_TO_POINTER(id), cg4_closure_finalize);
  return g_signal_connect_closure(inst, sig, c, after);
}

/* ---- main-loop sources ---- */
static gboolean cg4_source_cb(gpointer d) {
  return chicken_gtk4_source_dispatch(GPOINTER_TO_INT(d)) ? G_SOURCE_CONTINUE : G_SOURCE_REMOVE;
}
static guint cg4_timeout_add(guint ms, int id) {
  return g_timeout_add_full(G_PRIORITY_DEFAULT, ms, cg4_source_cb, GINT_TO_POINTER(id), cg4_destroy_notify);
}
static guint cg4_idle_add(int id) {
  return g_idle_add_full(G_PRIORITY_DEFAULT_IDLE, cg4_source_cb, GINT_TO_POINTER(id), cg4_destroy_notify);
}

static GMainLoop *cg4_loop = NULL;
static void cg4_main(void) {
  GMainLoop *prev = cg4_loop;
  GMainLoop *l = g_main_loop_new(NULL, FALSE);
  cg4_loop = l;
  g_main_loop_run(l);
  g_main_loop_unref(l);
  cg4_loop = prev;
}
static void cg4_main_quit(void) { if (cg4_loop) g_main_loop_quit(cg4_loop); }

/* ---- drawing area ---- */
static void cg4_draw_cb(GtkDrawingArea *a, cairo_t *cr, int w, int h, gpointer d) {
  chicken_gtk4_draw_dispatch(GPOINTER_TO_INT(d), a, cr, w, h);
}
static void cg4_set_draw_func(void *area, int id) {
  gtk_drawing_area_set_draw_func(GTK_DRAWING_AREA(area), cg4_draw_cb,
                                 GINT_TO_POINTER(id), cg4_destroy_notify);
}

/* ---- async (GAsyncReadyCallback) ---- */
static void cg4_async_cb(GObject *src, GAsyncResult *res, gpointer d) {
  chicken_gtk4_async_dispatch(GPOINTER_TO_INT(d), src, res);
}

/* ---- GValue helpers ---- */
static int cg4_value_kind(const GValue *v) {
  if (!v || !G_IS_VALUE(v)) return 0;
  switch (G_TYPE_FUNDAMENTAL(G_VALUE_TYPE(v))) {
  case G_TYPE_BOOLEAN: return 1;
  case G_TYPE_CHAR: case G_TYPE_UCHAR: case G_TYPE_INT: case G_TYPE_UINT:
  case G_TYPE_LONG: case G_TYPE_ULONG: case G_TYPE_INT64: case G_TYPE_UINT64:
  case G_TYPE_ENUM: case G_TYPE_FLAGS: return 2;
  case G_TYPE_FLOAT: case G_TYPE_DOUBLE: return 3;
  case G_TYPE_STRING: return 4;
  case G_TYPE_POINTER: case G_TYPE_BOXED: case G_TYPE_OBJECT:
  case G_TYPE_INTERFACE: case G_TYPE_PARAM: case G_TYPE_VARIANT: return 5;
  default: return 0;
  }
}
static void *cg4_value_nth(void *arr, int i) { return &((GValue *)arr)[i]; }
static int cg4_value_get_bool(const GValue *v) { return g_value_get_boolean(v); }
static gint64 cg4_value_get_int(const GValue *v) {
  switch (G_TYPE_FUNDAMENTAL(G_VALUE_TYPE(v))) {
  case G_TYPE_CHAR:    return g_value_get_schar(v);
  case G_TYPE_UCHAR:   return g_value_get_uchar(v);
  case G_TYPE_INT:     return g_value_get_int(v);
  case G_TYPE_UINT:    return g_value_get_uint(v);
  case G_TYPE_LONG:    return g_value_get_long(v);
  case G_TYPE_ULONG:   return (gint64)g_value_get_ulong(v);
  case G_TYPE_INT64:   return g_value_get_int64(v);
  case G_TYPE_UINT64:  return (gint64)g_value_get_uint64(v);
  case G_TYPE_ENUM:    return g_value_get_enum(v);
  case G_TYPE_FLAGS:   return g_value_get_flags(v);
  case G_TYPE_BOOLEAN: return g_value_get_boolean(v);
  default: return 0;
  }
}
static double cg4_value_get_double(const GValue *v) {
  if (G_VALUE_HOLDS_FLOAT(v)) return g_value_get_float(v);
  return g_value_get_double(v);
}
static const char *cg4_value_get_string(const GValue *v) { return g_value_get_string(v); }
static void *cg4_value_get_pointer(const GValue *v) { return v->data[0].v_pointer; }

static int cg4_set_int(GValue *v, gint64 x) {
  switch (G_TYPE_FUNDAMENTAL(G_VALUE_TYPE(v))) {
  case G_TYPE_BOOLEAN: g_value_set_boolean(v, x != 0); return 1;
  case G_TYPE_CHAR:    g_value_set_schar(v, (gint8)x); return 1;
  case G_TYPE_UCHAR:   g_value_set_uchar(v, (guchar)x); return 1;
  case G_TYPE_INT:     g_value_set_int(v, (gint)x); return 1;
  case G_TYPE_UINT:    g_value_set_uint(v, (guint)x); return 1;
  case G_TYPE_LONG:    g_value_set_long(v, (glong)x); return 1;
  case G_TYPE_ULONG:   g_value_set_ulong(v, (gulong)x); return 1;
  case G_TYPE_INT64:   g_value_set_int64(v, x); return 1;
  case G_TYPE_UINT64:  g_value_set_uint64(v, (guint64)x); return 1;
  case G_TYPE_ENUM:    g_value_set_enum(v, (gint)x); return 1;
  case G_TYPE_FLAGS:   g_value_set_flags(v, (guint)x); return 1;
  case G_TYPE_FLOAT:   g_value_set_float(v, (gfloat)x); return 1;
  case G_TYPE_DOUBLE:  g_value_set_double(v, (gdouble)x); return 1;
  default: return 0;
  }
}
static int cg4_set_double(GValue *v, double x) {
  switch (G_TYPE_FUNDAMENTAL(G_VALUE_TYPE(v))) {
  case G_TYPE_FLOAT:  g_value_set_float(v, (gfloat)x); return 1;
  case G_TYPE_DOUBLE: g_value_set_double(v, x); return 1;
  default: return cg4_set_int(v, (gint64)x);
  }
}
static int cg4_set_bool(GValue *v, int b) {
  switch (G_TYPE_FUNDAMENTAL(G_VALUE_TYPE(v))) {
  case G_TYPE_BOOLEAN: g_value_set_boolean(v, b); return 1;
  case G_TYPE_POINTER: case G_TYPE_BOXED: case G_TYPE_OBJECT:
  case G_TYPE_INTERFACE: case G_TYPE_STRING: case G_TYPE_VARIANT:
    if (!b) { g_value_reset(v); return 1; }   /* #f -> NULL */
    return 0;
  default: return cg4_set_int(v, b ? 1 : 0);
  }
}
static int cg4_set_string(GValue *v, const char *s) {
  GType t = G_VALUE_TYPE(v);
  switch (G_TYPE_FUNDAMENTAL(t)) {
  case G_TYPE_STRING: g_value_set_string(v, s); return 1;
  case G_TYPE_ENUM: {
    GEnumClass *k = g_type_class_ref(t);
    GEnumValue *e = g_enum_get_value_by_nick(k, s);
    if (!e) e = g_enum_get_value_by_name(k, s);
    if (e) g_value_set_enum(v, e->value);
    g_type_class_unref(k);
    return e != NULL;
  }
  case G_TYPE_FLAGS: {
    GFlagsClass *k = g_type_class_ref(t);
    GFlagsValue *f = g_flags_get_value_by_nick(k, s);
    if (!f) f = g_flags_get_value_by_name(k, s);
    if (f) g_value_set_flags(v, f->value);
    g_type_class_unref(k);
    return f != NULL;
  }
  default: return 0;
  }
}
static int cg4_set_pointer(GValue *v, void *p) {
  switch (G_TYPE_FUNDAMENTAL(G_VALUE_TYPE(v))) {
  case G_TYPE_POINTER: g_value_set_pointer(v, p); return 1;
  case G_TYPE_BOXED:   g_value_set_boxed(v, p); return 1;
  case G_TYPE_OBJECT: case G_TYPE_INTERFACE:
    if (p && !g_type_is_a(G_OBJECT_TYPE(p), G_VALUE_TYPE(v))) return 0;
    g_value_set_object(v, p); return 1;
  case G_TYPE_VARIANT: g_value_set_variant(v, p); return 1;
  default: return 0;
  }
}
static void cg4_value_free(GValue *v) {
  if (!v) return;
  if (G_IS_VALUE(v)) g_value_unset(v);
  g_free(v);
}

/* ---- properties ---- */
static GParamSpec *cg4_find_prop(void *o, const char *name) {
  if (!G_IS_OBJECT(o)) return NULL;
  return g_object_class_find_property(G_OBJECT_GET_CLASS(o), name);
}
static GValue *cg4_prop_new_value(void *o, const char *name) {
  GParamSpec *p = cg4_find_prop(o, name);
  GValue *v;
  if (!p) return NULL;
  v = g_new0(GValue, 1);
  g_value_init(v, G_PARAM_SPEC_VALUE_TYPE(p));
  return v;
}
static void cg4_prop_commit(void *o, const char *name, GValue *v) {
  g_object_set_property(G_OBJECT(o), name, v);
  cg4_value_free(v);
}
static GValue *cg4_prop_get(void *o, const char *name) {
  GValue *v = cg4_prop_new_value(o, name);
  if (v) g_object_get_property(G_OBJECT(o), name, v);
  return v;
}

/* ---- types ---- */
/* "GtkCheckButton" -> "gtk_check_button_get_type" -> call it */
static GType cg4_lookup_type(const char *name) {
  GType t = g_type_from_name(name);
  GString *s; GModule *self; gpointer fn = NULL;
  size_t i, n = strlen(name);
  if (t) return t;
  s = g_string_new(NULL);
  for (i = 0; i < n; i++) {
    char c = name[i];
    if (g_ascii_isupper(c) && i > 0) {
      char p = name[i-1], nx = (i + 1 < n) ? name[i+1] : 0;
      if (g_ascii_islower(p) || g_ascii_isdigit(p) || (g_ascii_isupper(p) && g_ascii_islower(nx)))
        g_string_append_c(s, '_');
    }
    g_string_append_c(s, g_ascii_tolower(c));
  }
  g_string_append(s, "_get_type");
  self = g_module_open(NULL, 0);
  if (self) {
    if (g_module_symbol(self, s->str, &fn) && fn) t = ((GType (*)(void))fn)();
    g_module_close(self);
  }
  g_string_free(s, TRUE);
  return t;
}
static void *cg4_object_new(const char *name) {
  GType t = cg4_lookup_type(name);
  if (!t || !G_TYPE_IS_OBJECT(t) || G_TYPE_IS_ABSTRACT(t)) return NULL;
  return g_object_new(t, NULL);
}
static const char *cg4_type_name_of(void *o) {
  return G_IS_OBJECT(o) ? G_OBJECT_TYPE_NAME(o) : NULL;
}
static int cg4_is_a(void *o, const char *name) {
  GType t = cg4_lookup_type(name);
  return t && G_IS_OBJECT(o) && g_type_is_a(G_OBJECT_TYPE(o), t);
}

/* ---- string vectors ---- */
static char **cg4_strv_new(int n) { return g_new0(char *, n + 1); }
static void cg4_strv_set(char **v, int i, const char *s) { v[i] = g_strdup(s); }
static void cg4_strv_free(char **v) { g_strfreev(v); }

/* ---- misc helpers ---- */
static char *cg4_text_buffer_get_all(void *b) {
  GtkTextIter s, e;
  gtk_text_buffer_get_bounds(GTK_TEXT_BUFFER(b), &s, &e);
  return gtk_text_buffer_get_text(GTK_TEXT_BUFFER(b), &s, &e, FALSE);
}
static void cg4_load_css(const char *css) {
  GtkCssProvider *p = gtk_css_provider_new();
  gtk_css_provider_load_from_string(p, css);
  gtk_style_context_add_provider_for_display(gdk_display_get_default(),
      GTK_STYLE_PROVIDER(p), GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
  g_object_unref(p);
}
static void *cg4_simple_action_new(const char *name) {
  return g_simple_action_new(name, NULL);
}
static void *cg4_alert_dialog_new(const char *msg) {
  return gtk_alert_dialog_new("%s", msg);
}

/* async starters + finishers */
static void cg4_alert_dialog_choose(void *d, void *parent, int id) {
  gtk_alert_dialog_choose(GTK_ALERT_DIALOG(d), parent, NULL, cg4_async_cb, GINT_TO_POINTER(id));
}
static int cg4_alert_dialog_choose_finish(void *d, void *res) {
  return gtk_alert_dialog_choose_finish(GTK_ALERT_DIALOG(d), G_ASYNC_RESULT(res), NULL);
}
static void cg4_file_dialog_start(void *d, void *parent, int mode, int id) {
  GtkFileDialog *fd = GTK_FILE_DIALOG(d);
  switch (mode) {
  case 0: gtk_file_dialog_open(fd, parent, NULL, cg4_async_cb, GINT_TO_POINTER(id)); break;
  case 1: gtk_file_dialog_save(fd, parent, NULL, cg4_async_cb, GINT_TO_POINTER(id)); break;
  default: gtk_file_dialog_select_folder(fd, parent, NULL, cg4_async_cb, GINT_TO_POINTER(id)); break;
  }
}
static char *cg4_file_dialog_finish(void *d, void *res, int mode) {
  GtkFileDialog *fd = GTK_FILE_DIALOG(d);
  GFile *f;
  char *path;
  switch (mode) {
  case 0: f = gtk_file_dialog_open_finish(fd, G_ASYNC_RESULT(res), NULL); break;
  case 1: f = gtk_file_dialog_save_finish(fd, G_ASYNC_RESULT(res), NULL); break;
  default: f = gtk_file_dialog_select_folder_finish(fd, G_ASYNC_RESULT(res), NULL); break;
  }
  if (!f) return NULL;
  path = g_file_get_path(f);
  g_object_unref(f);
  return path;
}

/* ---- additions in 1.3 ---- */
static void cg4_beep(void) {
  GdkDisplay *d = gdk_display_get_default();
  if (d) gdk_display_beep(d);
}
static void cg4_clipboard_set_text(void *w, const char *text) {
  gdk_clipboard_set_text(gtk_widget_get_clipboard(GTK_WIDGET(w)), text);
}
static void cg4_clipboard_read_text(void *w, int id) {
  gdk_clipboard_read_text_async(gtk_widget_get_clipboard(GTK_WIDGET(w)), NULL,
                                cg4_async_cb, GINT_TO_POINTER(id));
}
static char *cg4_clipboard_read_finish(void *clipboard, void *res) {
  return gdk_clipboard_read_text_finish(GDK_CLIPBOARD(clipboard),
                                        G_ASYNC_RESULT(res), NULL);
}

/* The first error of the load in progress, or line 0 if there is none. */
static int cg4_css_line = 0;
static char *cg4_css_message = NULL;
static void cg4_css_error(GtkCssProvider *p, GtkCssSection *section,
                          GError *error, gpointer data) {
  if (cg4_css_line) return;
  cg4_css_line = 1 + (int) gtk_css_section_get_start_location(section)->lines;
  g_free(cg4_css_message);
  cg4_css_message = g_strdup(error->message);
}
static void *cg4_style_sheet_new(void) {
  GtkCssProvider *p = gtk_css_provider_new();
  g_signal_connect(p, "parsing-error", G_CALLBACK(cg4_css_error), NULL);
  gtk_style_context_add_provider_for_display(gdk_display_get_default(),
      GTK_STYLE_PROVIDER(p), GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
  return p;                              /* the caller keeps this reference */
}
static int cg4_style_sheet_load(void *p, const char *css) {
  cg4_css_line = 0;
  gtk_css_provider_load_from_string(GTK_CSS_PROVIDER(p), css);
  return cg4_css_line;
}
static const char *cg4_style_sheet_message(void) { return cg4_css_message; }

/* ---- additions in 1.2 ---- */
static void cg4_file_dialog_set_initial_folder_path(void *d, const char *path) {
  GFile *f = g_file_new_for_path(path);
  gtk_file_dialog_set_initial_folder(GTK_FILE_DIALOG(d), f);
  g_object_unref(f);
}

/* ---- additions in 1.1 ---- */
static void cg4_popover_set_pointing_to(void *p, int x, int y, int w, int h) {
  GdkRectangle r;
  r.x = x; r.y = y; r.width = w; r.height = h;
  gtk_popover_set_pointing_to(GTK_POPOVER(p), &r);
}

/* keyval the key would give with no modifiers (Shift+1 -> 1), 0 if unknown */
static guint cg4_key_base_keyval(void *ctl, guint keycode) {
  GtkEventController *c = GTK_EVENT_CONTROLLER(ctl);
  GdkEvent *ev = gtk_event_controller_get_current_event(c);
  GtkWidget *w = gtk_event_controller_get_widget(c);
  guint kv = 0;
  int eff = 0, level = 0;
  GdkModifierType consumed = 0;
  if (ev == NULL || w == NULL) return 0;
  if (!gdk_display_translate_key(gtk_widget_get_display(w), keycode, 0,
                                 (int) gdk_key_event_get_layout(ev),
                                 &kv, &eff, &level, &consumed))
    return 0;
  return kv;
}

static void cg4_widget_get_color(void *w, double *out) {
#if GTK_CHECK_VERSION(4, 10, 0)
  GdkRGBA c;
  gtk_widget_get_color(GTK_WIDGET(w), &c);
  out[0] = c.red; out[1] = c.green; out[2] = c.blue; out[3] = c.alpha;
#else
  out[0] = out[1] = out[2] = 0.0; out[3] = 1.0;
#endif
}

static void cg4_text_extents(void *cr, const char *s, double *out) {
  cairo_text_extents_t e;
  cairo_text_extents((cairo_t *) cr, s, &e);
  out[0] = e.x_bearing; out[1] = e.y_bearing;
  out[2] = e.width;     out[3] = e.height;
  out[4] = e.x_advance; out[5] = e.y_advance;
}

static void *cg4_file_filter_store_new(void) {
  return g_list_store_new(GTK_TYPE_FILE_FILTER);
}

static void *cg4_drop_target_new_file(void) {
  return gtk_drop_target_new(G_TYPE_FILE, GDK_ACTION_COPY);
}

/* V is the GValue* a "drop" handler receives; returns a g_malloc'd path or NULL */
static char *cg4_value_file_path(void *v0) {
  const GValue *v = (const GValue *) v0;
  GFile *f;
  if (v == NULL || !G_VALUE_HOLDS(v, G_TYPE_FILE)) return NULL;
  f = g_value_get_object(v);
  return f ? g_file_get_path(f) : NULL;
}
<#

;;; ------------------------------------------------------------------
;;; Callback registry (id -> Scheme procedure)

(define %callbacks (make-vector 128 #f))
(define %free-ids '())
(define %next-id 0)

(define %pop-release (foreign-lambda int "cg4_pop_release"))

(define (%grow!)
  (let* ((old %callbacks)
         (n (vector-length old))
         (new (make-vector (* 2 n) #f)))
    (do ((i 0 (+ i 1))) ((= i n))
      (vector-set! new i (vector-ref old i)))
    (set! %callbacks new)))

(define (%release! id)
  (vector-set! %callbacks id #f)
  (set! %free-ids (cons id %free-ids)))

(define (%drain-released!)
  (let loop ()
    (let ((id (%pop-release)))
      (when (>= id 0)
        (%release! id)
        (loop)))))

(define (%register proc)
  (%drain-released!)
  (let ((id (if (pair? %free-ids)
                (let ((id (car %free-ids)))
                  (set! %free-ids (cdr %free-ids))
                  id)
                (let ((id %next-id))
                  (set! %next-id (+ id 1))
                  (when (>= id (vector-length %callbacks)) (%grow!))
                  id))))
    (vector-set! %callbacks id proc)
    id))

;; Errors must never unwind through GTK's C frames: report and continue.
(define-syntax %guarded
  (syntax-rules ()
    ((_ default body ...)
     (handle-exceptions exn
         (begin
           (print-error-message exn (current-error-port) "Error in GTK callback")
           default)
       body ...))))

;;; ------------------------------------------------------------------
;;; GValue <-> Scheme

(define %value-kind       (foreign-lambda int "cg4_value_kind" c-pointer))
(define %value-nth        (foreign-lambda c-pointer "cg4_value_nth" c-pointer int))
(define %value-get-bool   (foreign-lambda bool "cg4_value_get_bool" c-pointer))
(define %value-get-int    (foreign-lambda integer64 "cg4_value_get_int" c-pointer))
(define %value-get-double (foreign-lambda double "cg4_value_get_double" c-pointer))
(define %value-get-string (foreign-lambda c-string "cg4_value_get_string" c-pointer))
(define %value-get-ptr    (foreign-lambda c-pointer "cg4_value_get_pointer" c-pointer))
(define %value-set-bool   (foreign-lambda bool "cg4_set_bool" c-pointer bool))
(define %value-set-int    (foreign-lambda bool "cg4_set_int" c-pointer integer64))
(define %value-set-double (foreign-lambda bool "cg4_set_double" c-pointer double))
(define %value-set-string (foreign-lambda bool "cg4_set_string" c-pointer c-string))
(define %value-set-ptr    (foreign-lambda bool "cg4_set_pointer" c-pointer c-pointer))
(define %value-free       (foreign-lambda void "cg4_value_free" c-pointer))

(define (gvalue->scheme v)
  (case (%value-kind v)
    ((1) (%value-get-bool v))
    ((2) (%value-get-int v))
    ((3) (%value-get-double v))
    ((4) (%value-get-string v))
    ((5) (%value-get-ptr v))
    (else #f)))

;; Store X into the (already typed) GValue V.  Returns #t on success.
(define (scheme->gvalue! v x)
  (cond ((boolean? x) (%value-set-bool v x))
        ((exact-integer? x) (%value-set-int v x))
        ((real? x) (%value-set-double v (exact->inexact x)))
        ((string? x) (%value-set-string v x))
        ((keyword? x) (%value-set-string v (keyword->string x)))
        ((symbol? x) (%value-set-string v (symbol->string x)))
        ((pointer? x) (%value-set-ptr v x))
        (else #f)))

(define (%name x)
  (cond ((string? x) x)
        ((keyword? x) (keyword->string x))
        ((symbol? x) (symbol->string x))
        (else (error "expected a string or symbol name" x))))

;;; ------------------------------------------------------------------
;;; Entry points called from C

(define-external (chicken_gtk4_dispatch (int id) (int n) (c-pointer params) (c-pointer ret))
  void
  (let ((proc (vector-ref %callbacks id)))
    (when proc
      (let* ((args (let loop ((i (- n 1)) (acc '()))
                     (if (< i 0)
                         acc
                         (loop (- i 1) (cons (gvalue->scheme (%value-nth params i)) acc)))))
             (result (%guarded (void) (apply proc args))))
        (when (and ret (> (%value-kind ret) 0))
          (scheme->gvalue! ret result))))))

(define-external (chicken_gtk4_source_dispatch (int id)) bool
  (let ((proc (vector-ref %callbacks id)))
    (and proc (%guarded #f (proc)) #t)))

(define-external (chicken_gtk4_draw_dispatch (int id) (c-pointer area) (c-pointer cr)
                                             (int w) (int h))
  void
  (let ((proc (vector-ref %callbacks id)))
    (when proc (%guarded (void) (proc area cr w h)))))

(define-external (chicken_gtk4_async_dispatch (int id) (c-pointer src) (c-pointer res))
  void
  (let ((proc (vector-ref %callbacks id)))
    (%release! id)
    (when proc (%guarded (void) (proc src res)))))

;;; ------------------------------------------------------------------
;;; GObject core

(define g-object-ref      (foreign-lambda c-pointer "g_object_ref" c-pointer))
(define g-object-ref-sink (foreign-lambda c-pointer "g_object_ref_sink" c-pointer))
(define g-object-unref    (foreign-safe-lambda void "g_object_unref" c-pointer))
(define g-type-name-of    (foreign-lambda c-string "cg4_type_name_of" c-pointer))
(define %is-a             (foreign-safe-lambda bool "cg4_is_a" c-pointer c-string))
(define %object-new       (foreign-safe-lambda c-pointer "cg4_object_new" c-string))
(define %prop-new-value   (foreign-lambda c-pointer "cg4_prop_new_value" c-pointer c-string))
(define %prop-commit      (foreign-safe-lambda void "cg4_prop_commit" c-pointer c-string c-pointer))
(define %prop-get         (foreign-safe-lambda c-pointer "cg4_prop_get" c-pointer c-string))

(define (g-is-a? obj type-name) (and obj (%is-a obj type-name)))

(define (set-property! obj name value)
  (let* ((name (%name name))
         (v (%prop-new-value obj name)))
    (unless v
      (error 'set-property! "no such property" name (g-type-name-of obj)))
    (if (scheme->gvalue! v value)
        (%prop-commit obj name v)
        (begin
          (%value-free v)
          (error 'set-property! "cannot convert value for property" name value)))))

(define (set-properties! obj . name/values)
  (let loop ((l name/values))
    (cond ((null? l) obj)
          ((null? (cdr l)) (error 'set-properties! "odd number of arguments" name/values))
          (else (set-property! obj (car l) (cadr l))
                (loop (cddr l))))))

(define (get-property obj name)
  (let* ((name (%name name))
         (v (%prop-get obj name)))
    (unless v
      (error 'get-property "no such property" name (g-type-name-of obj)))
    (let ((x (gvalue->scheme v)))
      (%value-free v)
      x)))

;; (g-object-new "GtkButton" 'label "Hi" 'hexpand #t)
(define (g-object-new type-name . name/values)
  (let ((obj (%object-new type-name)))
    (unless obj (error 'g-object-new "unknown or abstract GObject type" type-name))
    (apply set-properties! obj name/values)
    obj))

;;; ------------------------------------------------------------------
;;; Signals

(define %signal-connect
  (foreign-safe-lambda unsigned-long "cg4_signal_connect" c-pointer c-string int bool))

(define (%connect obj signal proc after?)
  (let* ((id (%register proc))
         (h (%signal-connect obj (%name signal) id after?)))
    (when (zero? h)
      (%release! id)
      (error 'g-signal-connect "no such signal" (%name signal) (g-type-name-of obj)))
    h))

;; The handler receives the emitting instance followed by the signal args.
(define (g-signal-connect obj signal proc) (%connect obj signal proc #f))
(define (g-signal-connect-after obj signal proc) (%connect obj signal proc #t))
(define on g-signal-connect)

(define g-signal-handler-disconnect
  (foreign-safe-lambda void "g_signal_handler_disconnect" c-pointer unsigned-long))
(define g-signal-handler-block
  (foreign-safe-lambda void "g_signal_handler_block" c-pointer unsigned-long))
(define g-signal-handler-unblock
  (foreign-safe-lambda void "g_signal_handler_unblock" c-pointer unsigned-long))

;;; ------------------------------------------------------------------
;;; Main loop, timeouts

(define %timeout-add (foreign-safe-lambda unsigned-int "cg4_timeout_add" unsigned-int int))
(define %idle-add    (foreign-safe-lambda unsigned-int "cg4_idle_add" int))

;; PROC is called with no arguments; return #t to keep the source running.
(define (g-timeout-add ms proc) (%timeout-add ms (%register proc)))
(define (g-idle-add proc) (%idle-add (%register proc)))
(define g-source-remove (foreign-safe-lambda bool "g_source_remove" unsigned-int))

(define g-main-context-iteration
  (let ((f (foreign-safe-lambda bool "g_main_context_iteration" c-pointer bool)))
    (lambda (#!optional (may-block #t)) (f #f may-block))))
(define g-main-context-pending
  (let ((f (foreign-safe-lambda bool "g_main_context_pending" c-pointer)))
    (lambda () (f #f))))

(define gtk-init      (foreign-safe-lambda void "gtk_init"))
(define gtk-main      (foreign-safe-lambda void "cg4_main"))
(define gtk-main-quit (foreign-safe-lambda void "cg4_main_quit"))

;;; ------------------------------------------------------------------
;;; Constants

(define g-application-default-flags 0)
(define g-application-non-unique (foreign-value "G_APPLICATION_NON_UNIQUE" int))

(define gtk-orientation-horizontal (foreign-value "GTK_ORIENTATION_HORIZONTAL" int))
(define gtk-orientation-vertical   (foreign-value "GTK_ORIENTATION_VERTICAL" int))

(define gtk-align-fill     (foreign-value "GTK_ALIGN_FILL" int))
(define gtk-align-start    (foreign-value "GTK_ALIGN_START" int))
(define gtk-align-end      (foreign-value "GTK_ALIGN_END" int))
(define gtk-align-center   (foreign-value "GTK_ALIGN_CENTER" int))
(define gtk-align-baseline (foreign-value "GTK_ALIGN_BASELINE_FILL" int))

(define gtk-policy-always    (foreign-value "GTK_POLICY_ALWAYS" int))
(define gtk-policy-automatic (foreign-value "GTK_POLICY_AUTOMATIC" int))
(define gtk-policy-never     (foreign-value "GTK_POLICY_NEVER" int))
(define gtk-policy-external  (foreign-value "GTK_POLICY_EXTERNAL" int))

(define gtk-wrap-none      (foreign-value "GTK_WRAP_NONE" int))
(define gtk-wrap-char      (foreign-value "GTK_WRAP_CHAR" int))
(define gtk-wrap-word      (foreign-value "GTK_WRAP_WORD" int))
(define gtk-wrap-word-char (foreign-value "GTK_WRAP_WORD_CHAR" int))

(define gdk-shift-mask   (foreign-value "GDK_SHIFT_MASK" int))
(define gdk-control-mask (foreign-value "GDK_CONTROL_MASK" int))
(define gdk-alt-mask     (foreign-value "GDK_ALT_MASK" int))
(define gdk-super-mask   (foreign-value "GDK_SUPER_MASK" int))

(define cairo-font-slant-normal  (foreign-value "CAIRO_FONT_SLANT_NORMAL" int))
(define cairo-font-slant-italic  (foreign-value "CAIRO_FONT_SLANT_ITALIC" int))
(define cairo-font-weight-normal (foreign-value "CAIRO_FONT_WEIGHT_NORMAL" int))
(define cairo-font-weight-bold   (foreign-value "CAIRO_FONT_WEIGHT_BOLD" int))

;; Symbol shortcuts, so (gtk-box-new 'vertical 6) works.
(define (->orientation o)
  (case o
    ((horizontal h) gtk-orientation-horizontal)
    ((vertical v) gtk-orientation-vertical)
    (else o)))
(define (->align a)
  (case a
    ((fill) gtk-align-fill) ((start) gtk-align-start) ((end) gtk-align-end)
    ((center) gtk-align-center) ((baseline) gtk-align-baseline)
    (else a)))
(define (->policy p)
  (case p
    ((always) gtk-policy-always) ((automatic auto) gtk-policy-automatic)
    ((never) gtk-policy-never) ((external) gtk-policy-external)
    (else p)))
(define (->wrap w)
  (case w
    ((none) gtk-wrap-none) ((char) gtk-wrap-char)
    ((word) gtk-wrap-word) ((word-char) gtk-wrap-word-char)
    (else w)))

;;; ------------------------------------------------------------------
;;; Applications

(define gtk-application-new
  (let ((f (foreign-safe-lambda c-pointer "gtk_application_new" c-string int)))
    (lambda (id #!optional (flags g-application-default-flags)) (f id flags))))

(define g-application-run
  (let ((f (foreign-safe-lambda int "g_application_run" c-pointer int c-pointer)))
    (lambda (app) (f app 0 #f))))

(define g-application-quit (foreign-safe-lambda void "g_application_quit" c-pointer))

;; Convenience: create an app, call (ACTIVATE app) on "activate", run it.
(define (gtk-run app-id activate #!optional (flags g-application-default-flags))
  (let ((app (gtk-application-new app-id flags)))
    (g-signal-connect app "activate" (lambda (app . _) (activate app)))
    (let ((status (g-application-run app)))
      (g-object-unref app)
      status)))

;;; ------------------------------------------------------------------
;;; Actions and menus

(define g-simple-action-new (foreign-safe-lambda c-pointer "cg4_simple_action_new" c-string))
(define g-simple-action-set-enabled
  (foreign-safe-lambda void "g_simple_action_set_enabled" c-pointer bool))
(define g-action-map-add-action
  (foreign-safe-lambda void "g_action_map_add_action" c-pointer c-pointer))

(define %strv-new  (foreign-lambda c-pointer "cg4_strv_new" int))
(define %strv-set  (foreign-lambda void "cg4_strv_set" c-pointer int c-string))
(define %strv-free (foreign-lambda void "cg4_strv_free" c-pointer))

(define (%call-with-strv strings proc)
  (let ((v (%strv-new (length strings))))
    (let loop ((l strings) (i 0))
      (unless (null? l)
        (%strv-set v i (car l))
        (loop (cdr l) (+ i 1))))
    (let ((r (proc v)))
      (%strv-free v)
      r)))

;; (gtk-application-set-accels-for-action app "app.quit" '("<Control>q"))
(define gtk-application-set-accels-for-action
  (let ((f (foreign-safe-lambda void "gtk_application_set_accels_for_action"
                                c-pointer c-string c-pointer)))
    (lambda (app action accels)
      (%call-with-strv accels (lambda (v) (f app action v))))))

;; Add an app-level action named NAME (use "app.NAME" in menus).
(define (gtk-application-add-action app name proc #!optional accels)
  (let ((a (g-simple-action-new name)))
    (g-signal-connect a "activate" (lambda _ (proc)))
    (g-action-map-add-action app a)
    (g-object-unref a)
    (when accels
      (gtk-application-set-accels-for-action app (string-append "app." name) accels))
    a))

(define g-menu-new (foreign-safe-lambda c-pointer "g_menu_new"))
(define g-menu-append (foreign-safe-lambda void "g_menu_append" c-pointer c-string c-string))
(define g-menu-append-submenu
  (foreign-safe-lambda void "g_menu_append_submenu" c-pointer c-string c-pointer))
(define g-menu-append-section
  (foreign-safe-lambda void "g_menu_append_section" c-pointer c-string c-pointer))
(define gtk-application-set-menubar
  (foreign-safe-lambda void "gtk_application_set_menubar" c-pointer c-pointer))
(define gtk-application-window-set-show-menubar
  (foreign-safe-lambda void "gtk_application_window_set_show_menubar" c-pointer bool))
(define gtk-popover-menu-bar-new-from-model
  (foreign-safe-lambda c-pointer "gtk_popover_menu_bar_new_from_model" c-pointer))
(define gtk-menu-button-new (foreign-safe-lambda c-pointer "gtk_menu_button_new"))
(define gtk-menu-button-set-menu-model
  (foreign-safe-lambda void "gtk_menu_button_set_menu_model" c-pointer c-pointer))
(define gtk-menu-button-set-icon-name
  (foreign-safe-lambda void "gtk_menu_button_set_icon_name" c-pointer c-string))
(define gtk-menu-button-set-label
  (foreign-safe-lambda void "gtk_menu_button_set_label" c-pointer c-string))

;;; ------------------------------------------------------------------
;;; Windows

(define gtk-window-new (foreign-safe-lambda c-pointer "gtk_window_new"))
(define gtk-application-window-new
  (foreign-safe-lambda c-pointer "gtk_application_window_new" c-pointer))
(define gtk-window-set-title (foreign-safe-lambda void "gtk_window_set_title" c-pointer c-string))
(define gtk-window-get-title (foreign-safe-lambda c-string "gtk_window_get_title" c-pointer))
(define gtk-window-set-default-size
  (foreign-safe-lambda void "gtk_window_set_default_size" c-pointer int int))
(define gtk-window-set-child (foreign-safe-lambda void "gtk_window_set_child" c-pointer c-pointer))
(define gtk-window-set-titlebar
  (foreign-safe-lambda void "gtk_window_set_titlebar" c-pointer c-pointer))
(define gtk-window-set-resizable
  (foreign-safe-lambda void "gtk_window_set_resizable" c-pointer bool))
(define gtk-window-set-modal (foreign-safe-lambda void "gtk_window_set_modal" c-pointer bool))
(define gtk-window-set-transient-for
  (foreign-safe-lambda void "gtk_window_set_transient_for" c-pointer c-pointer))
(define gtk-window-set-application
  (foreign-safe-lambda void "gtk_window_set_application" c-pointer c-pointer))
(define gtk-window-present    (foreign-safe-lambda void "gtk_window_present" c-pointer))
(define gtk-window-close      (foreign-safe-lambda void "gtk_window_close" c-pointer))
(define gtk-window-destroy    (foreign-safe-lambda void "gtk_window_destroy" c-pointer))
(define gtk-window-maximize   (foreign-safe-lambda void "gtk_window_maximize" c-pointer))
(define gtk-window-fullscreen (foreign-safe-lambda void "gtk_window_fullscreen" c-pointer))
(define gtk-window-unfullscreen (foreign-safe-lambda void "gtk_window_unfullscreen" c-pointer))

;;; ------------------------------------------------------------------
;;; GtkWidget

(define gtk-widget-set-visible (foreign-safe-lambda void "gtk_widget_set_visible" c-pointer bool))
(define gtk-widget-get-visible (foreign-safe-lambda bool "gtk_widget_get_visible" c-pointer))
(define gtk-widget-set-sensitive
  (foreign-safe-lambda void "gtk_widget_set_sensitive" c-pointer bool))
(define gtk-widget-get-sensitive
  (foreign-safe-lambda bool "gtk_widget_get_sensitive" c-pointer))
(define gtk-widget-set-hexpand (foreign-safe-lambda void "gtk_widget_set_hexpand" c-pointer bool))
(define gtk-widget-set-vexpand (foreign-safe-lambda void "gtk_widget_set_vexpand" c-pointer bool))
(define gtk-widget-set-halign
  (let ((f (foreign-safe-lambda void "gtk_widget_set_halign" c-pointer int)))
    (lambda (w a) (f w (->align a)))))
(define gtk-widget-set-valign
  (let ((f (foreign-safe-lambda void "gtk_widget_set_valign" c-pointer int)))
    (lambda (w a) (f w (->align a)))))
(define gtk-widget-set-margin-start
  (foreign-safe-lambda void "gtk_widget_set_margin_start" c-pointer int))
(define gtk-widget-set-margin-end
  (foreign-safe-lambda void "gtk_widget_set_margin_end" c-pointer int))
(define gtk-widget-set-margin-top
  (foreign-safe-lambda void "gtk_widget_set_margin_top" c-pointer int))
(define gtk-widget-set-margin-bottom
  (foreign-safe-lambda void "gtk_widget_set_margin_bottom" c-pointer int))
(define (gtk-widget-set-margins w top #!optional (end top) (bottom top) (start end))
  (gtk-widget-set-margin-top w top)
  (gtk-widget-set-margin-end w end)
  (gtk-widget-set-margin-bottom w bottom)
  (gtk-widget-set-margin-start w start))
(define gtk-widget-set-size-request
  (foreign-safe-lambda void "gtk_widget_set_size_request" c-pointer int int))
(define gtk-widget-get-width  (foreign-safe-lambda int "gtk_widget_get_width" c-pointer))
(define gtk-widget-get-height (foreign-safe-lambda int "gtk_widget_get_height" c-pointer))
(define gtk-widget-add-css-class
  (foreign-safe-lambda void "gtk_widget_add_css_class" c-pointer c-string))
(define gtk-widget-remove-css-class
  (foreign-safe-lambda void "gtk_widget_remove_css_class" c-pointer c-string))
(define gtk-widget-set-name (foreign-safe-lambda void "gtk_widget_set_name" c-pointer c-string))
(define gtk-widget-get-name (foreign-safe-lambda c-string "gtk_widget_get_name" c-pointer))
(define gtk-widget-set-tooltip-text
  (foreign-safe-lambda void "gtk_widget_set_tooltip_text" c-pointer c-string))
(define gtk-widget-set-cursor-from-name
  (foreign-safe-lambda void "gtk_widget_set_cursor_from_name" c-pointer c-string))
(define gtk-widget-grab-focus (foreign-safe-lambda bool "gtk_widget_grab_focus" c-pointer))
(define gtk-widget-queue-draw (foreign-safe-lambda void "gtk_widget_queue_draw" c-pointer))
(define gtk-widget-get-parent (foreign-safe-lambda c-pointer "gtk_widget_get_parent" c-pointer))
(define gtk-widget-get-root   (foreign-safe-lambda c-pointer "gtk_widget_get_root" c-pointer))
(define gtk-widget-get-first-child
  (foreign-safe-lambda c-pointer "gtk_widget_get_first_child" c-pointer))
(define gtk-widget-get-next-sibling
  (foreign-safe-lambda c-pointer "gtk_widget_get_next_sibling" c-pointer))
(define gtk-widget-add-controller
  (foreign-safe-lambda void "gtk_widget_add_controller" c-pointer c-pointer))

;;; ------------------------------------------------------------------
;;; Containers

(define gtk-box-new
  (let ((f (foreign-safe-lambda c-pointer "gtk_box_new" int int)))
    (lambda (orientation #!optional (spacing 0)) (f (->orientation orientation) spacing))))
(define gtk-box-append  (foreign-safe-lambda void "gtk_box_append" c-pointer c-pointer))
(define gtk-box-prepend (foreign-safe-lambda void "gtk_box_prepend" c-pointer c-pointer))
(define gtk-box-remove  (foreign-safe-lambda void "gtk_box_remove" c-pointer c-pointer))
(define gtk-box-set-homogeneous
  (foreign-safe-lambda void "gtk_box_set_homogeneous" c-pointer bool))
(define (gtk-box-append* box . children)
  (for-each (lambda (c) (gtk-box-append box c)) children)
  box)

(define gtk-grid-new (foreign-safe-lambda c-pointer "gtk_grid_new"))
(define gtk-grid-attach
  (let ((f (foreign-safe-lambda void "gtk_grid_attach" c-pointer c-pointer int int int int)))
    (lambda (grid child col row #!optional (width 1) (height 1))
      (f grid child col row width height))))
(define gtk-grid-set-row-spacing
  (foreign-safe-lambda void "gtk_grid_set_row_spacing" c-pointer unsigned-int))
(define gtk-grid-set-column-spacing
  (foreign-safe-lambda void "gtk_grid_set_column_spacing" c-pointer unsigned-int))
(define gtk-grid-set-row-homogeneous
  (foreign-safe-lambda void "gtk_grid_set_row_homogeneous" c-pointer bool))
(define gtk-grid-set-column-homogeneous
  (foreign-safe-lambda void "gtk_grid_set_column_homogeneous" c-pointer bool))

(define gtk-center-box-new (foreign-safe-lambda c-pointer "gtk_center_box_new"))
(define gtk-center-box-set-start-widget
  (foreign-safe-lambda void "gtk_center_box_set_start_widget" c-pointer c-pointer))
(define gtk-center-box-set-center-widget
  (foreign-safe-lambda void "gtk_center_box_set_center_widget" c-pointer c-pointer))
(define gtk-center-box-set-end-widget
  (foreign-safe-lambda void "gtk_center_box_set_end_widget" c-pointer c-pointer))

(define gtk-scrolled-window-new (foreign-safe-lambda c-pointer "gtk_scrolled_window_new"))
(define gtk-scrolled-window-set-child
  (foreign-safe-lambda void "gtk_scrolled_window_set_child" c-pointer c-pointer))
(define gtk-scrolled-window-set-policy
  (let ((f (foreign-safe-lambda void "gtk_scrolled_window_set_policy" c-pointer int int)))
    (lambda (sw h v) (f sw (->policy h) (->policy v)))))

(define gtk-frame-new (foreign-safe-lambda c-pointer "gtk_frame_new" c-string))
(define gtk-frame-set-child (foreign-safe-lambda void "gtk_frame_set_child" c-pointer c-pointer))

(define gtk-expander-new (foreign-safe-lambda c-pointer "gtk_expander_new" c-string))
(define gtk-expander-set-child
  (foreign-safe-lambda void "gtk_expander_set_child" c-pointer c-pointer))
(define gtk-expander-set-expanded
  (foreign-safe-lambda void "gtk_expander_set_expanded" c-pointer bool))

(define gtk-paned-new
  (let ((f (foreign-safe-lambda c-pointer "gtk_paned_new" int)))
    (lambda (o) (f (->orientation o)))))
(define gtk-paned-set-start-child
  (foreign-safe-lambda void "gtk_paned_set_start_child" c-pointer c-pointer))
(define gtk-paned-set-end-child
  (foreign-safe-lambda void "gtk_paned_set_end_child" c-pointer c-pointer))
(define gtk-paned-set-position
  (foreign-safe-lambda void "gtk_paned_set_position" c-pointer int))

(define gtk-overlay-new (foreign-safe-lambda c-pointer "gtk_overlay_new"))
(define gtk-overlay-set-child
  (foreign-safe-lambda void "gtk_overlay_set_child" c-pointer c-pointer))
(define gtk-overlay-add-overlay
  (foreign-safe-lambda void "gtk_overlay_add_overlay" c-pointer c-pointer))

(define gtk-stack-new (foreign-safe-lambda c-pointer "gtk_stack_new"))
(define gtk-stack-add-titled
  (foreign-safe-lambda c-pointer "gtk_stack_add_titled" c-pointer c-pointer c-string c-string))
(define gtk-stack-set-visible-child-name
  (foreign-safe-lambda void "gtk_stack_set_visible_child_name" c-pointer c-string))
(define gtk-stack-get-visible-child-name
  (foreign-safe-lambda c-string "gtk_stack_get_visible_child_name" c-pointer))
(define gtk-stack-switcher-new (foreign-safe-lambda c-pointer "gtk_stack_switcher_new"))
(define gtk-stack-switcher-set-stack
  (foreign-safe-lambda void "gtk_stack_switcher_set_stack" c-pointer c-pointer))

(define gtk-notebook-new (foreign-safe-lambda c-pointer "gtk_notebook_new"))
(define gtk-notebook-append-page
  (foreign-safe-lambda int "gtk_notebook_append_page" c-pointer c-pointer c-pointer))
(define gtk-notebook-get-current-page
  (foreign-safe-lambda int "gtk_notebook_get_current_page" c-pointer))
(define gtk-notebook-set-current-page
  (foreign-safe-lambda void "gtk_notebook_set_current_page" c-pointer int))

(define gtk-header-bar-new (foreign-safe-lambda c-pointer "gtk_header_bar_new"))
(define gtk-header-bar-pack-start
  (foreign-safe-lambda void "gtk_header_bar_pack_start" c-pointer c-pointer))
(define gtk-header-bar-pack-end
  (foreign-safe-lambda void "gtk_header_bar_pack_end" c-pointer c-pointer))
(define gtk-header-bar-set-title-widget
  (foreign-safe-lambda void "gtk_header_bar_set_title_widget" c-pointer c-pointer))

(define gtk-list-box-new (foreign-safe-lambda c-pointer "gtk_list_box_new"))
(define gtk-list-box-append
  (foreign-safe-lambda void "gtk_list_box_append" c-pointer c-pointer))
(define gtk-list-box-remove
  (foreign-safe-lambda void "gtk_list_box_remove" c-pointer c-pointer))
(define gtk-list-box-get-selected-row
  (foreign-safe-lambda c-pointer "gtk_list_box_get_selected_row" c-pointer))
(define gtk-list-box-row-get-index
  (foreign-safe-lambda int "gtk_list_box_row_get_index" c-pointer))

;;; ------------------------------------------------------------------
;;; Display widgets

(define gtk-label-new (foreign-safe-lambda c-pointer "gtk_label_new" c-string))
(define gtk-label-set-text (foreign-safe-lambda void "gtk_label_set_text" c-pointer c-string))
(define gtk-label-get-text (foreign-safe-lambda c-string "gtk_label_get_text" c-pointer))
(define gtk-label-set-markup (foreign-safe-lambda void "gtk_label_set_markup" c-pointer c-string))
(define gtk-label-set-wrap (foreign-safe-lambda void "gtk_label_set_wrap" c-pointer bool))
(define gtk-label-set-selectable
  (foreign-safe-lambda void "gtk_label_set_selectable" c-pointer bool))
(define gtk-label-set-xalign (foreign-safe-lambda void "gtk_label_set_xalign" c-pointer float))

(define gtk-image-new-from-icon-name
  (foreign-safe-lambda c-pointer "gtk_image_new_from_icon_name" c-string))
(define gtk-image-new-from-file
  (foreign-safe-lambda c-pointer "gtk_image_new_from_file" c-string))
(define gtk-image-set-pixel-size
  (foreign-safe-lambda void "gtk_image_set_pixel_size" c-pointer int))
(define gtk-picture-new-for-filename
  (foreign-safe-lambda c-pointer "gtk_picture_new_for_filename" c-string))

(define gtk-separator-new
  (let ((f (foreign-safe-lambda c-pointer "gtk_separator_new" int)))
    (lambda (o) (f (->orientation o)))))

(define gtk-spinner-new   (foreign-safe-lambda c-pointer "gtk_spinner_new"))
(define gtk-spinner-start (foreign-safe-lambda void "gtk_spinner_start" c-pointer))
(define gtk-spinner-stop  (foreign-safe-lambda void "gtk_spinner_stop" c-pointer))

(define gtk-progress-bar-new (foreign-safe-lambda c-pointer "gtk_progress_bar_new"))
(define gtk-progress-bar-set-fraction
  (foreign-safe-lambda void "gtk_progress_bar_set_fraction" c-pointer double))
(define gtk-progress-bar-get-fraction
  (foreign-safe-lambda double "gtk_progress_bar_get_fraction" c-pointer))
(define gtk-progress-bar-pulse (foreign-safe-lambda void "gtk_progress_bar_pulse" c-pointer))
(define gtk-progress-bar-set-text
  (foreign-safe-lambda void "gtk_progress_bar_set_text" c-pointer c-string))
(define gtk-progress-bar-set-show-text
  (foreign-safe-lambda void "gtk_progress_bar_set_show_text" c-pointer bool))

;;; ------------------------------------------------------------------
;;; Buttons and input widgets

(define gtk-button-new (foreign-safe-lambda c-pointer "gtk_button_new"))
(define gtk-button-new-with-label
  (foreign-safe-lambda c-pointer "gtk_button_new_with_label" c-string))
(define gtk-button-new-with-mnemonic
  (foreign-safe-lambda c-pointer "gtk_button_new_with_mnemonic" c-string))
(define gtk-button-new-from-icon-name
  (foreign-safe-lambda c-pointer "gtk_button_new_from_icon_name" c-string))
(define gtk-button-set-label (foreign-safe-lambda void "gtk_button_set_label" c-pointer c-string))
(define gtk-button-get-label (foreign-safe-lambda c-string "gtk_button_get_label" c-pointer))
(define gtk-button-set-child (foreign-safe-lambda void "gtk_button_set_child" c-pointer c-pointer))
(define gtk-button-set-icon-name
  (foreign-safe-lambda void "gtk_button_set_icon_name" c-pointer c-string))

;; (button "Label" (lambda () ...)) -- quick clickable button
(define (gtk-button label #!optional on-click)
  (let ((b (gtk-button-new-with-label label)))
    (when on-click (g-signal-connect b "clicked" (lambda _ (on-click))))
    b))

(define gtk-link-button-new-with-label
  (foreign-safe-lambda c-pointer "gtk_link_button_new_with_label" c-string c-string))

(define gtk-toggle-button-new-with-label
  (foreign-safe-lambda c-pointer "gtk_toggle_button_new_with_label" c-string))
(define gtk-toggle-button-get-active
  (foreign-safe-lambda bool "gtk_toggle_button_get_active" c-pointer))
(define gtk-toggle-button-set-active
  (foreign-safe-lambda void "gtk_toggle_button_set_active" c-pointer bool))

(define gtk-check-button-new-with-label
  (foreign-safe-lambda c-pointer "gtk_check_button_new_with_label" c-string))
(define gtk-check-button-get-active
  (foreign-safe-lambda bool "gtk_check_button_get_active" c-pointer))
(define gtk-check-button-set-active
  (foreign-safe-lambda void "gtk_check_button_set_active" c-pointer bool))
(define gtk-check-button-set-group
  (foreign-safe-lambda void "gtk_check_button_set_group" c-pointer c-pointer))

(define gtk-switch-new (foreign-safe-lambda c-pointer "gtk_switch_new"))
(define gtk-switch-get-active (foreign-safe-lambda bool "gtk_switch_get_active" c-pointer))
(define gtk-switch-set-active (foreign-safe-lambda void "gtk_switch_set_active" c-pointer bool))

(define gtk-entry-new (foreign-safe-lambda c-pointer "gtk_entry_new"))
(define gtk-password-entry-new (foreign-safe-lambda c-pointer "gtk_password_entry_new"))
(define gtk-search-entry-new (foreign-safe-lambda c-pointer "gtk_search_entry_new"))
(define gtk-entry-set-placeholder-text
  (foreign-safe-lambda void "gtk_entry_set_placeholder_text" c-pointer c-string))
(define gtk-entry-set-visibility
  (foreign-safe-lambda void "gtk_entry_set_visibility" c-pointer bool))
(define gtk-editable-get-text (foreign-safe-lambda c-string "gtk_editable_get_text" c-pointer))
(define gtk-editable-set-text
  (foreign-safe-lambda void "gtk_editable_set_text" c-pointer c-string))
(define gtk-editable-set-editable
  (foreign-safe-lambda void "gtk_editable_set_editable" c-pointer bool))

(define gtk-spin-button-new-with-range
  (foreign-safe-lambda c-pointer "gtk_spin_button_new_with_range" double double double))
(define gtk-spin-button-get-value
  (foreign-safe-lambda double "gtk_spin_button_get_value" c-pointer))
(define gtk-spin-button-get-value-as-int
  (foreign-safe-lambda int "gtk_spin_button_get_value_as_int" c-pointer))
(define gtk-spin-button-set-value
  (foreign-safe-lambda void "gtk_spin_button_set_value" c-pointer double))

(define gtk-scale-new-with-range
  (let ((f (foreign-safe-lambda c-pointer "gtk_scale_new_with_range" int double double double)))
    (lambda (o min max step) (f (->orientation o) min max step))))
(define gtk-scale-set-draw-value
  (foreign-safe-lambda void "gtk_scale_set_draw_value" c-pointer bool))
(define gtk-range-get-value (foreign-safe-lambda double "gtk_range_get_value" c-pointer))
(define gtk-range-set-value (foreign-safe-lambda void "gtk_range_set_value" c-pointer double))

(define gtk-string-list-append
  (foreign-safe-lambda void "gtk_string_list_append" c-pointer c-string))
(define gtk-string-list-get-string
  (foreign-safe-lambda c-string "gtk_string_list_get_string" c-pointer unsigned-int))
(define gtk-string-list-new
  (let ((f (foreign-safe-lambda c-pointer "gtk_string_list_new" c-pointer)))
    (lambda (#!optional (strings '()))
      (let ((l (f #f)))
        (for-each (lambda (s) (gtk-string-list-append l s)) strings)
        l))))
(define gtk-drop-down-new
  (foreign-safe-lambda c-pointer "gtk_drop_down_new" c-pointer c-pointer))
(define (gtk-drop-down-new-from-strings strings)
  (gtk-drop-down-new (gtk-string-list-new strings) #f))
(define gtk-drop-down-get-selected
  (foreign-safe-lambda unsigned-int "gtk_drop_down_get_selected" c-pointer))
(define gtk-drop-down-set-selected
  (foreign-safe-lambda void "gtk_drop_down_set_selected" c-pointer unsigned-int))
(define gtk-drop-down-get-model
  (foreign-safe-lambda c-pointer "gtk_drop_down_get_model" c-pointer))
(define (gtk-drop-down-get-selected-string dd)
  (let ((i (gtk-drop-down-get-selected dd)))
    (and (< i 4294967295)        ; GTK_INVALID_LIST_POSITION
         (gtk-string-list-get-string (gtk-drop-down-get-model dd) i))))

;;; ------------------------------------------------------------------
;;; Text view

(define gtk-text-view-new (foreign-safe-lambda c-pointer "gtk_text_view_new"))
(define gtk-text-view-get-buffer
  (foreign-safe-lambda c-pointer "gtk_text_view_get_buffer" c-pointer))
(define gtk-text-view-set-editable
  (foreign-safe-lambda void "gtk_text_view_set_editable" c-pointer bool))
(define gtk-text-view-set-monospace
  (foreign-safe-lambda void "gtk_text_view_set_monospace" c-pointer bool))
(define gtk-text-view-set-wrap-mode
  (let ((f (foreign-safe-lambda void "gtk_text_view_set_wrap_mode" c-pointer int)))
    (lambda (tv m) (f tv (->wrap m)))))
(define gtk-text-buffer-set-text
  (let ((f (foreign-safe-lambda void "gtk_text_buffer_set_text" c-pointer c-string int)))
    (lambda (buf text) (f buf text -1))))
(define gtk-text-buffer-get-text
  (foreign-safe-lambda c-string* "cg4_text_buffer_get_all" c-pointer))
(define (gtk-text-view-get-text tv) (gtk-text-buffer-get-text (gtk-text-view-get-buffer tv)))
(define (gtk-text-view-set-text tv s) (gtk-text-buffer-set-text (gtk-text-view-get-buffer tv) s))

;;; ------------------------------------------------------------------
;;; Event controllers

(define gtk-gesture-click-new (foreign-safe-lambda c-pointer "gtk_gesture_click_new"))
(define gtk-gesture-single-set-button
  (foreign-safe-lambda void "gtk_gesture_single_set_button" c-pointer unsigned-int))
(define gtk-event-controller-key-new
  (foreign-safe-lambda c-pointer "gtk_event_controller_key_new"))
(define gtk-event-controller-motion-new
  (foreign-safe-lambda c-pointer "gtk_event_controller_motion_new"))
(define gtk-event-controller-scroll-new
  (foreign-safe-lambda c-pointer "gtk_event_controller_scroll_new" int))
(define gdk-keyval-name (foreign-lambda c-string "gdk_keyval_name" unsigned-int))
(define gdk-keyval-from-name (foreign-lambda unsigned-int "gdk_keyval_from_name" c-string))

;; (on-key-press win (lambda (keyname state) ... #t-if-handled))
(define (on-key-press widget proc)
  (let ((c (gtk-event-controller-key-new)))
    (g-signal-connect c "key-pressed"
                      (lambda (ctl keyval keycode state)
                        (proc (gdk-keyval-name keyval) state)))
    (gtk-widget-add-controller widget c)
    c))

;; (on-click widget (lambda (n-press x y) ...) #!optional button)
(define (on-click widget proc #!optional (button 1))
  (let ((g (gtk-gesture-click-new)))
    (gtk-gesture-single-set-button g button)
    (g-signal-connect g "pressed" (lambda (gesture n x y) (proc n x y)))
    (gtk-widget-add-controller widget g)
    g))

;;; ------------------------------------------------------------------
;;; Drawing area + a small cairo subset

(define gtk-drawing-area-new (foreign-safe-lambda c-pointer "gtk_drawing_area_new"))
(define gtk-drawing-area-set-content-width
  (foreign-safe-lambda void "gtk_drawing_area_set_content_width" c-pointer int))
(define gtk-drawing-area-set-content-height
  (foreign-safe-lambda void "gtk_drawing_area_set_content_height" c-pointer int))
(define %set-draw-func (foreign-safe-lambda void "cg4_set_draw_func" c-pointer int))
;; PROC is called as (proc area cairo width height)
(define (gtk-drawing-area-set-draw-func area proc)
  (%set-draw-func area (%register proc)))

(define cairo-set-source-rgb
  (foreign-lambda void "cairo_set_source_rgb" c-pointer double double double))
(define cairo-set-source-rgba
  (foreign-lambda void "cairo_set_source_rgba" c-pointer double double double double))
(define cairo-set-line-width (foreign-lambda void "cairo_set_line_width" c-pointer double))
(define cairo-move-to (foreign-lambda void "cairo_move_to" c-pointer double double))
(define cairo-line-to (foreign-lambda void "cairo_line_to" c-pointer double double))
(define cairo-rel-line-to (foreign-lambda void "cairo_rel_line_to" c-pointer double double))
(define cairo-rectangle
  (foreign-lambda void "cairo_rectangle" c-pointer double double double double))
(define cairo-arc
  (foreign-lambda void "cairo_arc" c-pointer double double double double double))
(define cairo-new-path   (foreign-lambda void "cairo_new_path" c-pointer))
(define cairo-close-path (foreign-lambda void "cairo_close_path" c-pointer))
(define cairo-stroke     (foreign-lambda void "cairo_stroke" c-pointer))
(define cairo-stroke-preserve (foreign-lambda void "cairo_stroke_preserve" c-pointer))
(define cairo-fill       (foreign-lambda void "cairo_fill" c-pointer))
(define cairo-fill-preserve (foreign-lambda void "cairo_fill_preserve" c-pointer))
(define cairo-paint      (foreign-lambda void "cairo_paint" c-pointer))
(define cairo-save       (foreign-lambda void "cairo_save" c-pointer))
(define cairo-restore    (foreign-lambda void "cairo_restore" c-pointer))
(define cairo-translate  (foreign-lambda void "cairo_translate" c-pointer double double))
(define cairo-scale      (foreign-lambda void "cairo_scale" c-pointer double double))
(define cairo-rotate     (foreign-lambda void "cairo_rotate" c-pointer double))
(define cairo-select-font-face
  (let ((f (foreign-lambda void "cairo_select_font_face" c-pointer c-string int int)))
    (lambda (cr family #!optional (slant cairo-font-slant-normal)
                (weight cairo-font-weight-normal))
      (f cr family slant weight))))
(define cairo-set-font-size (foreign-lambda void "cairo_set_font_size" c-pointer double))
(define cairo-show-text     (foreign-lambda void "cairo_show_text" c-pointer c-string))

;;; ------------------------------------------------------------------
;;; CSS

;; Must be called after the display is open (e.g. inside "activate").
(define gtk-load-css (foreign-safe-lambda void "cg4_load_css" c-string))

;;; ------------------------------------------------------------------
;;; Dialogs (GTK >= 4.10 async API)

(define %alert-dialog-new (foreign-safe-lambda c-pointer "cg4_alert_dialog_new" c-string))
(define %alert-dialog-set-detail
  (foreign-safe-lambda void "gtk_alert_dialog_set_detail" c-pointer c-string))
(define %alert-dialog-set-buttons
  (foreign-safe-lambda void "gtk_alert_dialog_set_buttons" c-pointer c-pointer))
(define %alert-dialog-show
  (foreign-safe-lambda void "gtk_alert_dialog_show" c-pointer c-pointer))
(define %alert-dialog-choose
  (foreign-safe-lambda void "cg4_alert_dialog_choose" c-pointer c-pointer int))
(define %alert-dialog-choose-finish
  (foreign-safe-lambda int "cg4_alert_dialog_choose_finish" c-pointer c-pointer))

;; (gtk-message parent "Saved." #!optional detail)
(define (gtk-message parent message #!optional detail)
  (let ((d (%alert-dialog-new message)))
    (when detail (%alert-dialog-set-detail d detail))
    (%alert-dialog-show d parent)
    (g-object-unref d)))

;; (gtk-choose parent "Quit?" '("Cancel" "Quit") (lambda (index-or-#f) ...))
(define (gtk-choose parent message buttons proc #!key detail)
  (let ((d (%alert-dialog-new message)))
    (when detail (%alert-dialog-set-detail d detail))
    (%call-with-strv buttons (lambda (v) (%alert-dialog-set-buttons d v)))
    (%alert-dialog-choose
     d parent
     (%register (lambda (src res)
                  (let ((i (%alert-dialog-choose-finish d res)))
                    (g-object-unref d)
                    (proc (and (>= i 0) i))))))))

(define %file-dialog-new (foreign-safe-lambda c-pointer "gtk_file_dialog_new"))
(define %file-dialog-set-title
  (foreign-safe-lambda void "gtk_file_dialog_set_title" c-pointer c-string))
(define %file-dialog-set-initial-name
  (foreign-safe-lambda void "gtk_file_dialog_set_initial_name" c-pointer c-string))
(define %file-dialog-start
  (foreign-safe-lambda void "cg4_file_dialog_start" c-pointer c-pointer int int))
(define %file-dialog-finish
  (foreign-safe-lambda c-string* "cg4_file_dialog_finish" c-pointer c-pointer int))

(define %file-filter-new (foreign-safe-lambda c-pointer "gtk_file_filter_new"))
(define %file-filter-set-name
  (foreign-safe-lambda void "gtk_file_filter_set_name" c-pointer c-string))
(define %file-filter-add-suffix
  (foreign-safe-lambda void "gtk_file_filter_add_suffix" c-pointer c-string))
(define %file-filter-add-pattern
  (foreign-safe-lambda void "gtk_file_filter_add_pattern" c-pointer c-string))
(define %filter-store-new (foreign-safe-lambda c-pointer "cg4_file_filter_store_new"))
(define %list-store-append (foreign-safe-lambda void "g_list_store_append" c-pointer c-pointer))
(define %file-dialog-set-filters
  (foreign-safe-lambda void "gtk_file_dialog_set_filters" c-pointer c-pointer))

;; FILTERS: list of (name item ...).  An item containing * or ? is a glob
;; pattern ("*" = everything); any other item is a file suffix ("txt").
(define (%set-file-filters! d filters)
  (let ((store (%filter-store-new)))
    (for-each
     (lambda (spec)
       (let ((f (%file-filter-new)))
         (%file-filter-set-name f (car spec))
         (for-each (lambda (item)
                     (if (let loop ((i 0))
                           (and (< i (string-length item))
                                (or (memv (string-ref item i) '(#\* #\?))
                                    (loop (+ i 1)))))
                         (%file-filter-add-pattern f item)
                         (%file-filter-add-suffix f item)))
                   (cdr spec))
         (%list-store-append store f)
         (g-object-unref f)))
     filters)
    (%file-dialog-set-filters d store)
    (g-object-unref store)))

(define %file-dialog-set-initial-folder
  (foreign-safe-lambda void "cg4_file_dialog_set_initial_folder_path" c-pointer c-string))

(define (%file-dialog mode parent proc title initial-name #!optional filters initial-folder)
  (let ((d (%file-dialog-new)))
    (when title (%file-dialog-set-title d title))
    (when initial-folder (%file-dialog-set-initial-folder d initial-folder))
    (when initial-name (%file-dialog-set-initial-name d initial-name))
    (when (and filters (pair? filters)) (%set-file-filters! d filters))
    (%file-dialog-start
     d parent mode
     (%register (lambda (src res)
                  (let ((path (%file-dialog-finish d res mode)))
                    (g-object-unref d)
                    (proc path)))))))

;; PROC receives the chosen path, or #f if cancelled.
;; (gtk-file-open win proc title: "Open" filters: '(("Text" "txt") ("All" "*"))
;;                initial-folder: "/home/me/puzzles")
(define (gtk-file-open parent proc #!key title filters initial-folder)
  (%file-dialog 0 parent proc title #f filters initial-folder))
(define (gtk-file-save parent proc #!key title initial-name filters initial-folder)
  (%file-dialog 1 parent proc title initial-name filters initial-folder))
(define (gtk-folder-select parent proc #!key title initial-folder)
  (%file-dialog 2 parent proc title #f #f initial-folder))

;;; ------------------------------------------------------------------
;;; Additions in 1.1

;; widget tree
(define gtk-widget-set-parent
  (foreign-safe-lambda void "gtk_widget_set_parent" c-pointer c-pointer))
(define gtk-widget-unparent (foreign-safe-lambda void "gtk_widget_unparent" c-pointer))
(define gtk-widget-get-last-child
  (foreign-safe-lambda c-pointer "gtk_widget_get_last_child" c-pointer))
(define gtk-widget-set-focusable
  (foreign-safe-lambda void "gtk_widget_set_focusable" c-pointer bool))
;; the widget with keyboard focus in a window (or other GtkRoot), or #f
(define gtk-root-get-focus (foreign-safe-lambda c-pointer "gtk_root_get_focus" c-pointer))

;; (gtk-widget-get-color w) -> (red green blue alpha), the theme's text colour
(define %widget-get-color
  (foreign-safe-lambda void "cg4_widget_get_color" c-pointer f64vector))
(define (gtk-widget-get-color w)
  (let ((v (make-f64vector 4 0.0)))
    (%widget-get-color w v)
    (f64vector->list v)))

;; popovers.  A popover attached to an ordinary widget needs
;; (gtk-widget-set-parent pop widget), and gtk-widget-unparent before that
;; widget goes away.
(define gtk-popover-new (foreign-safe-lambda c-pointer "gtk_popover_new"))
(define gtk-popover-set-child
  (foreign-safe-lambda void "gtk_popover_set_child" c-pointer c-pointer))
(define gtk-popover-popup   (foreign-safe-lambda void "gtk_popover_popup" c-pointer))
(define gtk-popover-popdown (foreign-safe-lambda void "gtk_popover_popdown" c-pointer))
(define gtk-popover-present (foreign-safe-lambda void "gtk_popover_present" c-pointer))
(define gtk-popover-set-has-arrow
  (foreign-safe-lambda void "gtk_popover_set_has_arrow" c-pointer bool))
(define gtk-popover-set-pointing-to
  (let ((f (foreign-safe-lambda void "cg4_popover_set_pointing_to" c-pointer int int int int)))
    (lambda (pop x y #!optional (w 1) (h 1)) (f pop x y w h))))

;; event controllers
(define gtk-gesture-single-get-current-button
  (foreign-safe-lambda unsigned-int "gtk_gesture_single_get_current_button" c-pointer))
(define gtk-event-controller-get-widget
  (foreign-safe-lambda c-pointer "gtk_event_controller_get_widget" c-pointer))
(define gtk-phase-none    (foreign-value "GTK_PHASE_NONE" int))
(define gtk-phase-capture (foreign-value "GTK_PHASE_CAPTURE" int))
(define gtk-phase-bubble  (foreign-value "GTK_PHASE_BUBBLE" int))
(define gtk-phase-target  (foreign-value "GTK_PHASE_TARGET" int))
(define gtk-event-controller-set-propagation-phase
  (let ((f (foreign-safe-lambda void "gtk_event_controller_set_propagation_phase"
                                c-pointer int)))
    (lambda (ctl phase)
      (f ctl (case phase
               ((none) gtk-phase-none) ((capture) gtk-phase-capture)
               ((bubble) gtk-phase-bubble) ((target) gtk-phase-target)
               (else phase))))))

;; Inside a "key-pressed" handler: the keyval the same physical key gives
;; without modifiers (so Shift+1 -> the keyval of "1"); 0 if unknown.
(define gdk-key-base-keyval
  (foreign-safe-lambda unsigned-int "cg4_key_base_keyval" c-pointer unsigned-int))

;; (cairo-text-extents cr "text")
;;   -> #f64(x-bearing y-bearing width height x-advance y-advance)
(define %text-extents (foreign-lambda void "cg4_text_extents" c-pointer c-string f64vector))
(define (cairo-text-extents cr s)
  (let ((v (make-f64vector 6 0.0)))
    (%text-extents cr s v)
    v))

;; (cairo-set-dash cr '(4.0))  dashes on;  (cairo-set-dash cr '())  solid
(define %set-dash (foreign-lambda void "cairo_set_dash" c-pointer f64vector int double))
(define (cairo-set-dash cr dashes #!optional (offset 0.0))
  (let ((v (list->f64vector (map exact->inexact dashes))))
    (%set-dash cr v (length dashes) (exact->inexact offset))))

;; Replace a GtkDropDown's items with STRINGS.
(define (gtk-drop-down-set-strings dd strings)
  (let ((model (gtk-string-list-new strings)))
    (set-property! dd 'model model)
    (g-object-unref model)))

;; File drag-and-drop: PROC receives the dropped file's local path, or #f
;; for a file with no local path.  Returns the controller.
(define %drop-target-new-file (foreign-safe-lambda c-pointer "cg4_drop_target_new_file"))
(define %value-file-path (foreign-lambda c-string* "cg4_value_file_path" c-pointer))
(define (gtk-add-file-drop widget proc)
  (let ((t (%drop-target-new-file)))
    (g-signal-connect t "drop"
                      (lambda (target value x y)
                        (proc (and value (%value-file-path value)))
                        #t))
    (gtk-widget-add-controller widget t)
    t))
;;; ------------------------------------------------------------------
;;; Additions in 1.3

;; The desktop's own beep.  Silent if the desktop has beeps turned off.
(define gdk-beep (foreign-safe-lambda void "cg4_beep"))

;; The character code a key types, or 0 for a key such as Shift.
(define gdk-keyval-to-unicode
  (foreign-lambda unsigned-int32 "gdk_keyval_to_unicode" unsigned-int))

;; Copy text.  WIDGET says which display's clipboard to use.
(define gtk-clipboard-set-text
  (foreign-safe-lambda void "cg4_clipboard_set_text" c-pointer c-string))

;; Paste: PROC receives the text, or #f if there is none.  It is called
;; later, because the text may have to come from another program.
(define %clipboard-read (foreign-safe-lambda void "cg4_clipboard_read_text" c-pointer int))
(define %clipboard-read-finish
  (foreign-safe-lambda c-string* "cg4_clipboard_read_finish" c-pointer c-pointer))
(define (gtk-clipboard-get-text widget proc)
  (%clipboard-read
   widget
   (%register (lambda (clipboard res)
                (proc (%clipboard-read-finish clipboard res))))))

;; A style sheet whose rules can be replaced while the program runs:
;;   (define sheet (gtk-style-sheet-new))      ; after the display is open
;;   (gtk-style-sheet-load! sheet "label { color: red; }")
;; Loading returns #f, or the first error as a pair: (line . message).
;; The rules without errors are used in any case.
(define gtk-style-sheet-new (foreign-safe-lambda c-pointer "cg4_style_sheet_new"))
(define %style-sheet-load (foreign-safe-lambda int "cg4_style_sheet_load" c-pointer c-string))
(define %style-sheet-message (foreign-lambda c-string "cg4_style_sheet_message"))
(define (gtk-style-sheet-load! sheet css)
  (let ((line (%style-sheet-load sheet css)))
    (and (> line 0)
         (cons line (%style-sheet-message)))))

) ; end module
