# Readability of the whole app: larger text, more line spacing, space between
# list items and paragraphs. Nav tabs and pagination lists keep their layout.
APP_CSS <- "
body { font-size: 15px; line-height: 1.6; }
.tab-content h3 { margin-top: 32px; margin-bottom: 14px; }
.tab-content h4 { margin-top: 24px; margin-bottom: 12px; }
.tab-content h5 { margin-top: 18px; margin-bottom: 8px; font-weight: bold; }
.tab-content p { margin-bottom: 14px; }
.tab-content ul:not(.nav):not(.pagination),
.tab-content ol { margin-bottom: 18px; padding-left: 24px; }
.tab-content ul:not(.nav):not(.pagination) > li,
.tab-content ol > li { margin-bottom: 10px; }
.help-block { font-size: 14px; color: #5b6573; line-height: 1.5; }
.form-group { margin-bottom: 20px; }
.well { padding: 20px 22px; }
details.help-more > summary { cursor: pointer; color: #337ab7; font-size: 14px; margin-bottom: 6px; }
.welcome { max-width: 900px; font-size: 16px; }
.welcome ol > li { margin-bottom: 8px; }
table.preview-table thead td { min-width: 120px; }
"
