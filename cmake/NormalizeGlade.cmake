# Copy GLADE_IN to GLADE_OUT, normalizing Windows path separators used in
# pixbuf properties. Glade for Windows stores resource-relative image paths
# with backslashes (from GLib GFile, not configurable); glib-compile-resources
# and GtkBuilder resource lookups only ever use forward slashes, so a
# backslash entry silently yields no image at runtime.
file(READ "${GLADE_IN}" glade_content)
string(REPLACE "icons\\" "icons/" glade_content "${glade_content}")
file(WRITE "${GLADE_OUT}" "${glade_content}")
