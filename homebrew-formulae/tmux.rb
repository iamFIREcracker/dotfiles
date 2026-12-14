class Tmux < Formula
  desc "Terminal multiplexer (with the message-position patch)"
  homepage "https://tmux.github.io/"
  url "https://github.com/tmux/tmux/releases/download/3.8a/tmux-3.8a.tar.gz"
  sha256 "fabf29af2d69e2760f3d07aed912f281907290a25ec4459e31e4b8cff154d0c9"
  license "ISC"
  revision 1
  compatibility_version 1

  livecheck do
    url :stable
    regex(/v?(\d+(?:\.\d+)+[a-z]?)/i)
    strategy :github_latest
  end

  depends_on "pkgconf" => :build
  depends_on "libevent"
  depends_on "ncurses"
  depends_on "utf8proc"

  uses_from_macos "bison" => :build # for yacc

  on_macos do
    # https://github.com/tmux/tmux/blob/62044f02dff22d304da78ac81b69afcf84872ac7/CHANGES#L169-L170
    # https://github.com/tmux/tmux/issues/5385
    depends_on "jemalloc"
  end

  # Local patch: the "message-position" session option (status or bottom) can
  # put messages and the command prompt on the bottom line of the terminal,
  # over the panes, while the status line stays at the top.
  patch :DATA

  # runs a server as a test
  allow_network_access! :test

  def install
    args = %W[
      --enable-sixel
      --sysconfdir=#{etc}
      --enable-utf8proc
    ]

    # tmux finds the `tmux-256color` terminfo provided by our ncurses
    # and uses that as the default `TERM`, but this causes issues for
    # tools that link with the very old ncurses provided by macOS.
    # https://github.com/Homebrew/homebrew-core/issues/102748
    args << "--with-TERM=screen-256color" if OS.mac? && MacOS.version < :sonoma

    system "./configure", *args, *std_configure_args
    system "make", "install"

    pkgshare.install "example_tmux.conf"
  end

  def caveats
    <<~EOS
      Example configuration has been installed to:
        #{opt_pkgshare}
    EOS
  end

  test do
    system bin/"tmux", "-V"

    require "pty"

    socket = testpath/tap.user
    PTY.spawn bin/"tmux", "-S", socket, "-f", File::NULL
    sleep 10

    assert_path_exists socket
    assert_predicate socket, :socket?
    assert_equal "no server running on #{socket}", shell_output("#{bin}/tmux -S#{socket} list-sessions 2>&1", 1).chomp
  end
end

__END__
diff --git a/options-table.c b/options-table.c
index 4c20ce0..42a73a6 100644
--- a/options-table.c
+++ b/options-table.c
@@ -44,6 +44,9 @@ static const char *options_table_status_list[] = {
 static const char *options_table_message_line_list[] = {
 	"0", "1", "2", "3", "4", NULL
 };
+static const char *options_table_message_position_list[] = {
+	"status", "bottom", NULL
+};
 static const char *options_table_status_keys_list[] = {
 	"emacs", "vi", NULL
 };
@@ -925,6 +928,16 @@ const struct options_table_entry options_table[] = {
 	  .text = "Position (line) of messages and the command prompt."
 	},
 
+	{ .name = "message-position",
+	  .type = OPTIONS_TABLE_CHOICE,
+	  .scope = OPTIONS_TABLE_SESSION,
+	  .choices = options_table_message_position_list,
+	  .default_num = 0,
+	  .text = "Position of messages and the command prompt: on the status "
+		  "line, or on the bottom line when the status line is at the "
+		  "top."
+	},
+
 	{ .name = "message-style",
 	  .type = OPTIONS_TABLE_STRING,
 	  .scope = OPTIONS_TABLE_SESSION,
diff --git a/screen-redraw.c b/screen-redraw.c
index 3fb612a..f43a24f 100644
--- a/screen-redraw.c
+++ b/screen-redraw.c
@@ -1688,7 +1688,7 @@ redraw_draw(struct client *c, struct window_pane *wp, int flags)
 	struct screen		*sl;
 	struct redraw_scene	*scene;
 	struct window_pane	*loop;
-	u_int			 width, i, y, lines, j;
+	u_int			 width, i, y, ty, lines, bottom, j;
 	struct redraw_span	*first;
 	struct visible_ranges	*r;
 	struct visible_range	*rr;
@@ -1792,21 +1792,28 @@ redraw_draw(struct client *c, struct window_pane *wp, int flags)
 
 	if (flags & REDRAW_STATUS) {
 		lines = dctx.status_lines;
-		if (c->message_string != NULL || c->prompt != NULL)
+		bottom = 0;
+		if (c->message_string != NULL || c->prompt != NULL) {
 			lines = (lines == 0 ? 1 : lines);
+			bottom = status_message_at_bottom(c);
+		}
 		if (dctx.flags & REDRAW_STATUS_TOP)
 			y = 0;
 		else
 			y = c->tty.sy - lines;
 		sl = c->status.active;
-		for (i = 0; i < lines; i++) {
-			r = tty_check_overlay_range(tty, 0, y + i, tty->sx);
+		for (i = 0; i < lines + bottom; i++) {
+			if (i < lines)
+				ty = y + i;
+			else
+				ty = c->tty.sy - 1;
+			r = tty_check_overlay_range(tty, 0, ty, tty->sx);
 			for (j = 0; j < r->used; j++) {
 				rr = &r->ranges[j];
 				if (rr->nx == 0)
 					continue;
 				tty_draw_line(tty, sl, rr->px, i, rr->nx,
-				    rr->px, y + i, NULL);
+				    rr->px, ty, NULL);
 			}
 		}
 	}
diff --git a/status.c b/status.c
index 2f3c8f1..2d1e9af 100644
--- a/status.c
+++ b/status.c
@@ -121,7 +121,24 @@ status_line_size(struct client *c)
 	return (s->statuslines);
 }
 
-/* Get the prompt line number for client's session. 1 means at the bottom. */
+/*
+ * Are messages and the prompt drawn on the bottom line of the terminal, over
+ * the panes, while the status line is at the top?
+ */
+int
+status_message_at_bottom(struct client *c)
+{
+	struct session	*s = c->session;
+
+	if (status_line_size(c) == 0 || s->statusat != 0)
+		return (0);
+	return (options_get_number(s->options, "message-position") == 1);
+}
+
+/*
+ * Get the prompt line number for client's session. 1 means at the bottom.
+ * With message-position bottom, it is the line after the status lines.
+ */
 u_int
 status_prompt_line_at(struct client *c)
 {
@@ -131,6 +148,8 @@ status_prompt_line_at(struct client *c)
 	lines = status_line_size(c);
 	if (lines == 0)
 		return (0);
+	if (status_message_at_bottom(c))
+		return (lines);
 	line = options_get_number(s->options, "message-line");
 	if (line >= lines)
 		return (lines - 1);
@@ -465,7 +484,7 @@ status_message_redraw(struct client *c)
 	struct screen_write_ctx	 ctx;
 	struct session		*s = c->session;
 	struct screen		 old_screen;
-	u_int			 lines, messageline;
+	u_int			 lines, copy, messageline;
 	u_int			 ax, aw;
 	struct grid_cell	 gc;
 	struct format_tree	*ft;
@@ -479,6 +498,9 @@ status_message_redraw(struct client *c)
 	lines = status_line_size(c);
 	if (lines <= 1)
 		lines = 1;
+	copy = lines;
+	if (status_message_at_bottom(c))
+		lines++;
 	screen_init(sl->active, c->tty.sx, lines, 0);
 
 	messageline = status_prompt_line_at(c);
@@ -508,7 +530,7 @@ status_message_redraw(struct client *c)
 	format_free(ft);
 
 	screen_write_start(&ctx, sl->active);
-	screen_write_fast_copy(&ctx, &sl->screen, 0, 0, c->tty.sx, lines);
+	screen_write_fast_copy(&ctx, &sl->screen, 0, 0, c->tty.sx, copy);
 	screen_write_cursormove(&ctx, ax, messageline, 0);
 	format_draw(&ctx, &gc, aw, expanded, NULL, 0);
 	screen_write_stop(&ctx);
@@ -644,6 +666,8 @@ status_prompt_screen_line(struct client *c)
 	struct tty	*tty = &c->tty;
 	u_int		 n;
 
+	if (status_message_at_bottom(c))
+		return (tty->sy - 1);
 	if (options_get_number(c->session->options, "status-position") == 0)
 		return (status_prompt_line_at(c));
 	n = status_line_size(c) - status_prompt_line_at(c);
@@ -660,7 +684,7 @@ status_prompt_redraw(struct client *c)
 	struct screen_write_ctx	 ctx;
 	struct screen		 old_screen;
 	struct prompt_draw_data	 pdd;
-	u_int			 lines, ax, aw, promptline;
+	u_int			 lines, copy, ax, aw, promptline;
 
 	if (c->tty.sx == 0 || c->tty.sy == 0)
 		return (0);
@@ -669,6 +693,9 @@ status_prompt_redraw(struct client *c)
 	lines = status_line_size(c);
 	if (lines <= 1)
 		lines = 1;
+	copy = lines;
+	if (status_message_at_bottom(c))
+		lines++;
 	screen_init(sl->active, c->tty.sx, lines, 0);
 
 	promptline = status_prompt_line_at(c);
@@ -678,7 +705,7 @@ status_prompt_redraw(struct client *c)
 	status_message_area(c, &ax, &aw);
 
 	screen_write_start(&ctx, sl->active);
-	screen_write_fast_copy(&ctx, &sl->screen, 0, 0, c->tty.sx, lines);
+	screen_write_fast_copy(&ctx, &sl->screen, 0, 0, c->tty.sx, copy);
 
 	pdd.ctx = &ctx;
 	pdd.area_x = ax;
diff --git a/tmux.1 b/tmux.1
index b307484..265050b 100644
--- a/tmux.1
+++ b/tmux.1
@@ -5397,6 +5397,16 @@ and
 .Op Ic 0 | 1 | 2 | 3 | 4
 .Xc
 Set line on which status line messages and the command prompt are shown.
+.It Xo Ic message\-position
+.Op Ic status | bottom
+.Xc
+Set where messages and the command prompt are shown: on the status line
+(the default), or with
+.Ic bottom
+and the status line at the top, on the bottom line of the terminal, drawn
+over the panes while shown.
+.Ic message\-line
+is not used when they are shown on the bottom line.
 .It Ic message\-style Ar style
 Set status line message style.
 This is used for messages and for the command prompt.
diff --git a/tmux.h b/tmux.h
index b577e48..f16bba1 100644
--- a/tmux.h
+++ b/tmux.h
@@ -3400,6 +3400,7 @@ void	 server_unzoom_window(struct window *);
 void	 status_timer_start(struct client *);
 void	 status_timer_start_all(void);
 void	 status_update_cache(struct session *);
+int	 status_message_at_bottom(struct client *);
 u_int	 status_prompt_line_at(struct client *);
 int	 status_at_line(struct client *);
 u_int	 status_line_size(struct client *);
