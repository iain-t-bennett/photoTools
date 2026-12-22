#' Tags the people in a set of photos
#'
#' Shows the photos as a grid of thumbnails. Click photos to select them
#' (shift-click selects a range), then click a name or press its number key
#' (1 to 9) to tag every selected photo; doing it again removes the tag. Hold
#' alt (option) with a number key, or alt-click a tag, to mark "not this
#' person" instead, shown struck through, so the person is not added again
#' later. Click a tag to remove it. The photo last clicked is shown larger on
#' the right. New people can be added at the top and are written to
#' people_file straight away.
#'
#' The app only reads the photos: it never moves or changes them. Tags for this
#' session's photos are saved to file_out after every change. If file_out
#' already exists the session carries on from it; otherwise it starts from the
#' tags for these photos in file_in. Merge file_out back into a full list with
#' mergePeopleTags. Click "Done" to close: the app then returns file_out and the
#' file names of the photos in the session.
#'
#' @param files Paths of the photos, or a data frame with a SourceFile column
#'   (such as from getExif). File names must be unique.
#' @param people_file A csv of people (person_id, name, relation), see
#'   readPeopleList. Created when the first person is added.
#' @param file_out The csv this session's tags are written to, see
#'   readPeopleTags. Must not be file_in.
#' @param file_in Optional csv of existing tags. Only tags for these photos are
#'   used and the file is never written.
#' @param captions Optional data frame with columns file (file name) and
#'   caption, and optionally count (for example a head count): shown under each
#'   photo. With count, a button selects the photos with a count above 0.
#' @param thumb_dir Folder for the thumbnails, see extractThumbs
#'
#' @return a shiny app; when run, a list with file_out and files once "Done"
#'   is clicked
#' @export
#'
#' @examples
#' \dontrun{
#' res <- shiny::runApp(shnyTagPeople(
#'   files = pathtofiles("~/Pictures/holiday"),
#'   people_file = "~/Pictures/people.csv",
#'   file_in = "~/Pictures/people_tags.csv",
#'   file_out = tempfile(fileext = ".csv")))
#' all <- readPeopleTags("~/Pictures/people_tags.csv")
#' merged <- mergePeopleTags(all, readPeopleTags(res$file_out), res$files)
#' writePeopleTags(merged, "~/Pictures/people_tags.csv")
#' }
shnyTagPeople <- function(files, people_file, file_out, file_in = NULL, captions = NULL,
                          thumb_dir = tempfile("thumbs")) {
  paths <- if (is.data.frame(files)) files$SourceFile else files
  paths <- normalizePath(paths, mustWork = FALSE)
  gone <- !file.exists(paths)
  if (any(gone)) stop(sum(gone), " photos not found, for example ", paths[gone][1])
  if (anyDuplicated(basename(paths))) stop("File names must be unique")
  if (!is.null(file_in) &&
      normalizePath(file_in, mustWork = FALSE) == normalizePath(file_out, mustWork = FALSE)) {
    stop("file_out must not be file_in: the session is written to file_out and merged back afterwards")
  }

  # starting tags: carry on from file_out if a session was stopped part way
  if (file.exists(file_out)) {
    message("Carrying on from ", file_out)
    start <- readPeopleTags(file_out, paths)
  } else {
    start <- readPeopleTags(file_in, paths)
  }
  writePeopleTags(start, file_out)
  people <- readPeopleList(people_file)

  # photos as the page needs them
  info <- extractThumbs(paths, thumb_dir)
  dirs <- unique(dirname(paths))
  prefix <- paste0("tagpeople_src", seq_along(dirs))
  for (i in seq_along(dirs)) shiny::addResourcePath(prefix[i], dirs[i])
  shiny::addResourcePath("tagpeople_thumbs", normalizePath(thumb_dir))
  url_of <- function(dir_prefix, name) paste0(dir_prefix, "/", utils::URLencode(name, reserved = TRUE))
  viewable <- tolower(sub(".*\\.", "", paths)) %in% c("jpg", "jpeg", "png", "gif", "webp")
  taken <- as.POSIXct(info$taken, format = "%Y:%m:%d %H:%M:%S")
  photos <- tibble::tibble(
    file = info$file,
    thumb = ifelse(is.na(info$thumb), "", url_of("tagpeople_thumbs", basename(info$thumb))),
    full = ifelse(viewable, url_of(prefix[match(dirname(paths), dirs)], basename(paths)), ""),
    rotate = c(`3` = 180L, `6` = 90L, `8` = 270L)[as.character(info$orientation)],
    time = ifelse(is.na(taken), "", format(taken, "%a %d %b %Y %H:%M")),
    day = ifelse(is.na(taken), "", format(taken, "%Y-%m-%d")),
    caption = "", count = NA_real_)
  photos$rotate[is.na(photos$rotate)] <- 0L
  if (!is.null(captions)) {
    m <- match(photos$file, basename(captions$file))
    photos$caption <- dplyr::coalesce(as.character(captions$caption[m]), "")
    if ("count" %in% names(captions)) {
      photos$count <- suppressWarnings(as.numeric(sub("+", "", captions$count[m], fixed = TRUE)))
    }
  }
  has_count <- !is.null(captions) && "count" %in% names(captions)

  shiny::shinyApp(ui = TagPeopleUI(has_count),
                  server = TagPeopleServer(photos, people, start, people_file, file_out))
}

# rows as a list of named lists, the shape the page expects
as_rows <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  lapply(seq_len(nrow(df)), function(i) as.list(df[i, , drop = FALSE]))
}

TagPeopleServer <- function(photos, people, start, people_file, file_out) {
  function(input, output, session) {
    tags <- shiny::reactiveVal(start)
    folk <- shiny::reactiveVal(people)

    session$sendCustomMessage("tp_init", list(
      photos = as_rows(photos), people = as_rows(people[c("person_id", "name", "relation")]),
      tags = as_rows(start[c("file", "person_id", "status")])))

    shiny::observeEvent(input$tp_toggle, {
      v <- input$tp_toggle
      files <- intersect(unlist(v$files), photos$file)
      if (!v$person %in% folk()$person_id || !length(files)) return()
      new <- togglePeopleTags(tags(), files, v$person, v$status)
      writePeopleTags(new, file_out)
      tags(new)
      session$sendCustomMessage("tp_tags", as_rows(new[c("file", "person_id", "status")]))
    })

    shiny::observeEvent(input$btnAdd, {
      name <- trimws(input$txtName)
      if (!nzchar(name)) return()
      if (tolower(name) %in% tolower(folk()$name)) {
        shiny::showNotification(paste(name, "is already in the list"), type = "warning")
        return()
      }
      new <- addPerson(folk(), name, input$selRelation)
      write_csv_safely(new, people_file)
      folk(new)
      shiny::updateTextInput(session, "txtName", value = "")
      session$sendCustomMessage("tp_people", as_rows(new[c("person_id", "name", "relation")]))
    })

    shiny::observeEvent(input$btnDone, {
      shiny::stopApp(invisible(list(file_out = file_out, files = photos$file)))
    })
  }
}

TagPeopleUI <- function(has_count) {
  relations <- c("family", "self", "spouse", "partner", "child", "parent", "sibling",
                 "grandparent", "friend", "colleague", "other")
  shiny::fluidPage(
    shiny::tags$head(shiny::tags$style(shiny::HTML(tag_people_css)),
                     shiny::tags$script(shiny::HTML(tag_people_js))),
    shiny::div(class = "tp-top",
      shiny::div(id = "tp_people", class = "tp-row"),
      shiny::div(class = "tp-row",
        shiny::textInput("txtName", NULL, placeholder = "New person: name", width = "180px"),
        shiny::selectInput("selRelation", NULL, relations, width = "130px"),
        shiny::actionButton("btnAdd", "Add person"),
        shiny::tags$span(class = "tp-gap"),
        shiny::tags$select(id = "tp_filter"),
        shiny::tags$button(id = "tp_selvis", class = "btn btn-default", "Select shown"),
        if (has_count) shiny::tags$button(id = "tp_selcount", class = "btn btn-default", "Select with people"),
        shiny::tags$button(id = "tp_selnone", class = "btn btn-default", "Clear selection"),
        shiny::tags$span(id = "tp_status", class = "tp-status"),
        shiny::tags$span(class = "tp-gap"),
        shiny::actionButton("btnDone", "Done", class = "btn-primary")),
      shiny::tags$p(class = "tp-help",
        "Click photos to select (shift-click for a range), then click a name or press its number:",
        "again to remove. Alt + number, or alt-click a tag, marks \u201cnot this person\u201d.",
        "Click a tag to remove it. Esc clears the selection. Saved after every change.")),
    shiny::div(class = "tp-main",
      shiny::div(id = "tp_grid", class = "tp-grid"),
      shiny::div(class = "tp-side",
        shiny::div(id = "tp_preview", class = "tp-preview", "Click a photo to see it larger"),
        shiny::div(id = "tp_previnfo", class = "tp-previnfo")))
  )
}

tag_people_css <- "
body{background:#f6f6f4}
.tp-top{position:sticky;top:0;z-index:5;background:#fff;border-bottom:1px solid #ddd;padding:8px 4px;margin:0 -15px;padding-left:15px;padding-right:15px}
.tp-row{display:flex;flex-wrap:wrap;gap:6px;align-items:center;margin:3px 0}
.tp-row .form-group{margin:0}
.tp-gap{width:14px}
.tp-status{color:#666;font-size:12.5px}
.tp-help{color:#777;font-size:12px;margin:4px 0 0}
.tp-chip{border:1px solid #bbb;border-radius:14px;padding:2px 10px;background:#fafafa;cursor:pointer;user-select:none}
.tp-chip:hover{background:#e8efff}
.tp-chip .k,.tp-chip .r{color:#888;font-size:11px}
.tp-main{display:flex;gap:14px;margin-top:12px}
.tp-grid{flex:1;display:grid;grid-template-columns:repeat(auto-fill,minmax(190px,1fr));gap:10px;align-content:start}
.tp-side{width:36%;position:sticky;top:120px;align-self:flex-start}
.tp-preview{background:#fff;border-radius:8px;min-height:200px;display:flex;align-items:center;justify-content:center;color:#999;padding:6px}
.tp-preview img{max-width:100%;max-height:68vh}
.tp-previnfo{font-size:12.5px;color:#444;margin-top:6px}
.tp-card{background:#fff;border:3px solid transparent;border-radius:8px;padding:5px;cursor:pointer;box-shadow:0 1px 2px #0002}
.tp-card.sel{border-color:#2a6fdb;background:#eef4ff}
.tp-card.hide{display:none}
.tp-box{height:170px;display:flex;align-items:center;justify-content:center;background:#eee;border-radius:4px;overflow:hidden;color:#999;font-size:12px}
.tp-box img{max-width:160px;max-height:160px}
.tp-box img.full{max-width:100%;max-height:170px}
.tp-meta{font-size:11.5px;color:#555;margin-top:3px}
.tp-cap{font-size:11.5px;color:#444;margin-top:2px}
.tp-tags{display:flex;flex-wrap:wrap;gap:3px;margin-top:4px;min-height:18px}
.tp-tag{background:#2a6fdb;color:#fff;border-radius:10px;padding:0 7px;font-size:11.5px}
.tp-tag.no{background:#ddd;color:#844;text-decoration:line-through}
.tp-tag:hover{outline:2px solid #b33}
.tp-none{color:#aaa;font-size:11.5px;font-style:italic}
"

tag_people_js <- "
(function(){
  var P = [], PE = [], T = [], sel = new Set(), last = null;
  function esc(s){ return String(s == null ? '' : s).replace(/[&<>\"]/g, function(c){ return {'&':'&amp;','<':'&lt;','>':'&gt;','\"':'&quot;'}[c]; }); }
  function nameOf(id){ var p = PE.find(function(p){ return p.person_id === id; }); return p ? p.name : id; }
  function tagsOf(f){ return T.filter(function(t){ return t.file === f; }); }
  function send(pid, status, files){
    if (!files.length) return;
    Shiny.setInputValue('tp_toggle', {person: pid, status: status, files: files, nonce: Math.random()}, {priority: 'event'});
  }
  function selected(){ return Array.from(sel).map(function(i){ return P[i].file; }); }
  function renderPeople(){
    var box = document.getElementById('tp_people');
    box.innerHTML = PE.length ? '' : '<span class=\"tp-none\">No people yet: add them below.</span>';
    PE.forEach(function(p, i){
      var c = document.createElement('span'); c.className = 'tp-chip';
      c.innerHTML = (i < 9 ? '<span class=\"k\">' + (i + 1) + '</span> ' : '') + esc(p.name) +
        (p.relation ? ' <span class=\"r\">' + esc(p.relation) + '</span>' : '');
      c.onclick = function(e){ send(p.person_id, e.altKey ? 'no' : 'yes', selected()); };
      box.appendChild(c);
    });
    var f = document.getElementById('tp_filter'), keep = f.value;
    var days = Array.from(new Set(P.map(function(p){ return p.day; }).filter(Boolean))).sort();
    f.innerHTML = '<option value=\"all\">Show all</option><option value=\"untagged\">Show untagged</option>' +
      PE.map(function(p){ return '<option value=\"p:' + esc(p.person_id) + '\">With ' + esc(p.name) + '</option>'; }).join('') +
      days.map(function(d){ return '<option value=\"d:' + d + '\">Day ' + d + '</option>'; }).join('');
    f.value = keep || 'all'; if (f.selectedIndex < 0) f.value = 'all';
  }
  function shown(p){
    var v = document.getElementById('tp_filter').value || 'all';
    if (v === 'untagged') return !tagsOf(p.file).some(function(t){ return t.status === 'yes'; });
    if (v.indexOf('p:') === 0) return tagsOf(p.file).some(function(t){ return t.person_id === v.slice(2) && t.status === 'yes'; });
    if (v.indexOf('d:') === 0) return p.day === v.slice(2);
    return true;
  }
  function preview(p){
    var box = document.getElementById('tp_preview');
    box.innerHTML = p.full ? '<img src=\"' + p.full + '\" alt=\"\">' : (p.thumb ? '<img src=\"' + p.thumb +
      '\" style=\"transform:rotate(' + p.rotate + 'deg)\" alt=\"\">' : 'No preview');
    document.getElementById('tp_previnfo').innerHTML = '<b>' + esc(p.file) + '</b><br>' + esc(p.time) +
      (p.caption ? '<br>' + esc(p.caption) : '');
  }
  function renderGrid(){
    var g = document.getElementById('tp_grid'); g.innerHTML = '';
    P.forEach(function(p, i){
      var c = document.createElement('div'); c.className = 'tp-card'; c.id = 'tp_card_' + i;
      var img = p.thumb ? '<img loading=\"lazy\" src=\"' + p.thumb + '\" style=\"transform:rotate(' + p.rotate + 'deg)\" alt=\"\">' :
        (p.full ? '<img class=\"full\" loading=\"lazy\" src=\"' + p.full + '\" alt=\"\">' : 'no preview');
      c.innerHTML = '<div class=\"tp-box\">' + img + '</div><div class=\"tp-meta\"><b>' + (i + 1) + '</b> \\u00b7 ' + esc(p.time) +
        (p.count != null ? ' \\u00b7 count ' + p.count : '') + '</div>' +
        (p.caption ? '<div class=\"tp-cap\">' + esc(p.caption) + '</div>' : '') + '<div class=\"tp-tags\"></div>';
      c.onclick = function(e){
        var t = e.target.closest('.tp-tag');
        if (t) { send(t.dataset.p, (e.altKey && t.dataset.s === 'yes') ? 'no' : t.dataset.s, [p.file]); return; }
        if (e.shiftKey && last !== null) { for (var k = Math.min(last, i); k <= Math.max(last, i); k++) sel.add(k); }
        else if (sel.has(i)) sel.delete(i); else sel.add(i);
        last = i; preview(p); update();
      };
      g.appendChild(c);
    });
  }
  function update(){
    var done = 0;
    P.forEach(function(p, i){
      var c = document.getElementById('tp_card_' + i); if (!c) return;
      var ts = tagsOf(p.file);
      if (ts.some(function(t){ return t.status === 'yes'; })) done++;
      c.querySelector('.tp-tags').innerHTML = ts.length ? ts.map(function(t){
        return '<span class=\"tp-tag ' + t.status + '\" data-p=\"' + esc(t.person_id) + '\" data-s=\"' + t.status +
          '\" title=\"' + (t.status === 'yes' ? 'click: remove, alt-click: not this person' : 'click: remove') + '\">' +
          esc(nameOf(t.person_id)) + '</span>'; }).join('') : '<span class=\"tp-none\">no tags</span>';
      c.classList.toggle('sel', sel.has(i));
      c.classList.toggle('hide', !shown(p));
    });
    document.getElementById('tp_status').textContent = sel.size + ' selected \\u00b7 ' + done + ' of ' + P.length + ' tagged';
  }
  function visible(){ var out = []; P.forEach(function(p, i){ if (shown(p)) out.push(i); }); return out; }
  Shiny.addCustomMessageHandler('tp_init', function(m){ P = m.photos; PE = m.people; T = m.tags; renderPeople(); renderGrid(); update(); });
  Shiny.addCustomMessageHandler('tp_tags', function(m){ T = m; update(); });
  Shiny.addCustomMessageHandler('tp_people', function(m){ PE = m; renderPeople(); update(); });
  document.addEventListener('DOMContentLoaded', function(){
    document.getElementById('tp_filter').onchange = update;
    document.getElementById('tp_selvis').onclick = function(){ visible().forEach(function(i){ sel.add(i); }); update(); };
    var sc = document.getElementById('tp_selcount');
    if (sc) sc.onclick = function(){ sel.clear(); visible().forEach(function(i){ if (P[i].count > 0) sel.add(i); }); update(); };
    document.getElementById('tp_selnone').onclick = function(){ sel.clear(); update(); };
  });
  document.addEventListener('keydown', function(e){
    if (/INPUT|SELECT|TEXTAREA/.test(e.target.tagName)) return;
    if (e.key === 'Escape') { sel.clear(); update(); return; }
    var m = /^Digit([1-9])$/.exec(e.code);
    if (m && PE[m[1] - 1]) { e.preventDefault(); send(PE[m[1] - 1].person_id, e.altKey ? 'no' : 'yes', selected()); }
  });
})();
"
