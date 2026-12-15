# dropbox_api.py
#
# Downloads the most recent enrollment CSV from Dropbox into each report's
# dropbox_data/ folder. Those folders are gitignored: the file exists only on
# the machine running the pipeline and is never committed.
#
# Credentials come from environment variables (GitHub Actions secrets in CI).
# Never write credential values into this file.

import os
import sys

import dropbox

REQUIRED_VARS = ["DROPBOX_APP_KEY", "DROPBOX_APP_SECRET", "DROPBOX_REFRESH_TOKEN"]
missing = [v for v in REQUIRED_VARS if not os.environ.get(v)]
if missing:
    sys.exit(f"Missing environment variable(s): {', '.join(missing)}. "
             "Set them as GitHub Actions secrets (or export them locally).")

DROPBOX_FOLDER = "/Enrollment Data"
TARGET_DIRS = [
    "reports/Eligiblity_table_2526/dropbox_data",
    "reports/heatmap_districts/dropbox_data",
]

dbx = dropbox.Dropbox(
    oauth2_refresh_token=os.environ["DROPBOX_REFRESH_TOKEN"],
    app_key=os.environ["DROPBOX_APP_KEY"],
    app_secret=os.environ["DROPBOX_APP_SECRET"],
)

# List every file in the folder (follow pagination for large folders)
res = dbx.files_list_folder(DROPBOX_FOLDER)
entries = list(res.entries)
while res.has_more:
    res = dbx.files_list_folder_continue(res.cursor)
    entries.extend(res.entries)

files = [e for e in entries
         if isinstance(e, dropbox.files.FileMetadata) and e.name.lower().endswith(".csv")]
if not files:
    sys.exit(f"No CSV files found in {DROPBOX_FOLDER}.")

latest = max(files, key=lambda f: f.server_modified)

for d in TARGET_DIRS:
    os.makedirs(d, exist_ok=True)
    dbx.files_download_to_file(os.path.join(d, latest.name), latest.path_display)

print(f"Downloaded {latest.name} to: {', '.join(TARGET_DIRS)}")
