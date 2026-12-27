local_tag_db <- function(env = parent.frame()) {
  testthat::skip_if_not_installed("RSQLite")

  conn <- pool::dbPool(RSQLite::SQLite(), dbname = ":memory:")
  withr::defer(pool::poolClose(conn), envir = env)
  DBI::dbExecute(
    conn,
    "CREATE TABLE categories (
      category_id INTEGER PRIMARY KEY,
      category_name TEXT UNIQUE NOT NULL,
      category_source TEXT
    )"
  )
  DBI::dbExecute(
    conn,
    "CREATE TABLE tags (
      tag_id INTEGER PRIMARY KEY,
      tag_name TEXT UNIQUE NOT NULL,
      category_id INTEGER
    )"
  )
  DBI::dbExecute(
    conn,
    "CREATE TABLE games_tags_map (
      gidb_id INTEGER,
      tag_id INTEGER,
      PRIMARY KEY (gidb_id, tag_id)
    )"
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO categories (category_name) VALUES ('genre')"
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO tags (tag_name, category_id) VALUES ('TBS', 1)"
  )
  conn
}

test_that("new-tag form contains the existing category choices", {
  form <- new_tag_form(
    ns = shiny::NS("tags"),
    categories = c("genre", "theme")
  )
  html <- as.character(form)

  expect_match(html, "<option value=\"genre\">genre</option>", fixed = TRUE)
  expect_match(html, "<option value=\"theme\">theme</option>", fixed = TRUE)
})

test_that("tags are grouped into category sections with escaped pill text", {
  tags <- data.frame(
    tag_id = 1:4,
    category_name = c("genre", "genre", NA, "content & theme"),
    tag_name = c("Strategy", "TBS", "standalone", "<experimental>")
  )
  html <- as.character(grouped_tag_pills(tags, shiny::NS("tags")("remove_tag")))

  expect_match(html, "game-tag-category", fixed = TRUE)
  expect_match(html, "game-tag-category-name\">genre<", fixed = TRUE)
  expect_match(html, "game-tag-category-name\">Uncategorized<", fixed = TRUE)
  expect_match(html, "content &amp; theme", fixed = TRUE)
  expect_match(html, "&lt;experimental&gt;", fixed = TRUE)
  expect_false(grepl("<experimental>", html, fixed = TRUE))
  expect_length(
    regmatches(
      html,
      gregexpr(
        'class="preview-pill pill-tag"',
        html,
        fixed = TRUE
      )
    )[[1]],
    4
  )
})

test_that("games without tags get an empty-state message", {
  html <- as.character(grouped_tag_pills(data.frame(
    tag_id = integer(),
    category_name = character(),
    tag_name = character()
  )))

  expect_match(html, "game-tags-empty", fixed = TRUE)
  expect_match(html, "No tags yet", fixed = TRUE)
})

test_that("a trash action beside the pill sends its tag ID to a namespaced input", {
  html <- as.character(removable_tag_pill(
    7L,
    "TBS",
    shiny::NS("tags")("remove_tag")
  ))

  expect_match(html, 'class="game-tag-item"', fixed = TRUE)
  expect_match(
    html,
    '<span class="preview-pill pill-tag">TBS</span>',
    fixed = TRUE
  )
  expect_match(html, 'class="game-tag-remove"', fixed = TRUE)
  expect_match(html, '<svg', fixed = TRUE)
  expect_match(html, 'data-tag-id="7"', fixed = TRUE)
  expect_match(
    html,
    "Shiny.setInputValue(&#39;tags-remove_tag&#39;",
    fixed = TRUE
  )
  expect_match(html, "{priority: &#39;event&#39;}", fixed = TRUE)
  expect_match(html, 'aria-label="Remove tag TBS"', fixed = TRUE)
  expect_false(grepl(">×<", html, fixed = TRUE))
})

test_that("removing a game-tag mapping preserves shared records", {
  conn <- local_tag_db()
  DBI::dbExecute(
    conn,
    "INSERT INTO games_tags_map (gidb_id, tag_id) VALUES (1, 1), (2, 1)"
  )

  expect_true(db_remove_game_tag(conn, 1L, 1L))
  expect_false(db_remove_game_tag(conn, 1L, 1L))
  expect_identical(
    DBI::dbGetQuery(conn, "SELECT gidb_id, tag_id FROM games_tags_map"),
    data.frame(gidb_id = 2L, tag_id = 1L)
  )
  expect_identical(
    DBI::dbGetQuery(conn, "SELECT tag_id, tag_name FROM tags"),
    data.frame(tag_id = 1L, tag_name = "TBS")
  )
  expect_identical(db_read_all_categories(conn), "genre")
})

test_that("tag choices are restricted to the selected category", {
  conn <- local_tag_db()

  DBI::dbExecute(
    conn,
    "INSERT INTO games_tags_map (gidb_id, tag_id) VALUES (1, 1)"
  )
  expect_identical(
    db_read_game_tags(conn, 1L),
    data.frame(tag_id = 1L, tag_name = "TBS", category_name = "genre")
  )
  expect_identical(db_read_all_tags(conn, category = "genre"), "TBS")
  expect_identical(
    db_read_all_tags(conn, category = "new-category"),
    character()
  )
})

test_that("an existing tag cannot be recreated in another category", {
  conn <- local_tag_db()

  expect_error(
    db_add_game_tag(conn, 1L, "new-category", "TBS"),
    class = "tag_category_conflict",
    regexp = 'Tag "TBS" already exists in category "genre".',
    fixed = TRUE
  )
  expect_identical(
    DBI::dbGetQuery(conn, "SELECT category_name FROM categories")$category_name,
    "genre"
  )
  expect_identical(
    DBI::dbGetQuery(conn, "SELECT count(*) AS n FROM games_tags_map")$n,
    0L
  )
})

test_that("an existing tag can be linked to another game once", {
  conn <- local_tag_db()

  result <- db_add_game_tag(conn, 1L, "genre", "TBS")

  expect_identical(result$tag_id, 1L)
  expect_identical(
    DBI::dbGetQuery(conn, "SELECT gidb_id, tag_id FROM games_tags_map"),
    data.frame(gidb_id = 1L, tag_id = 1L)
  )
  expect_error(
    db_add_game_tag(conn, 1L, "genre", "TBS"),
    class = "tag_already_on_game",
    regexp = 'Tag "TBS" is already added to this game.',
    fixed = TRUE
  )
  expect_identical(
    DBI::dbGetQuery(conn, "SELECT count(*) AS n FROM games_tags_map")$n,
    1L
  )
})

test_that("required tag fields reject missing and malformed values", {
  conn <- local_tag_db()
  invalid_values <- list(NULL, character(), NA, NA_character_, "", c("1", "2"))

  for (value in invalid_values) {
    expect_error(
      db_add_game_tag(conn, value, "genre", "Strategy"),
      "A game, category, tag, and category source are required.",
      fixed = TRUE
    )
  }
  expect_error(
    db_add_game_tag(conn, 1L, character(), "Strategy"),
    "A game, category, tag, and category source are required.",
    fixed = TRUE
  )
  expect_error(
    db_add_game_tag(conn, 1L, "genre", NA_character_),
    "A game, category, tag, and category source are required.",
    fixed = TRUE
  )
  expect_identical(
    DBI::dbGetQuery(conn, "SELECT count(*) AS n FROM games_tags_map")$n,
    0L
  )
})

test_that("an existing tag without a category cannot be recreated", {
  conn <- local_tag_db()
  DBI::dbExecute(conn, "UPDATE tags SET category_id = NULL WHERE tag_id = 1")

  expect_error(
    db_add_game_tag(conn, 1L, "genre", "TBS"),
    class = "tag_category_conflict",
    regexp = 'Tag "TBS" already exists. Use that category or choose a different tag name.',
    fixed = TRUE
  )
})

test_that("a genuinely new tag is written once", {
  conn <- local_tag_db()

  result <- db_add_game_tag(conn, 1L, "genre", "Strategy")

  expect_identical(result$gidb_id, 1L)
  expect_identical(
    db_read_all_tags(conn, category = "genre"),
    c("Strategy", "TBS")
  )
  expect_identical(
    DBI::dbGetQuery(conn, "SELECT gidb_id, tag_id FROM games_tags_map"),
    data.frame(gidb_id = 1L, tag_id = 2L)
  )
})

test_that("a new category and its tag are created in one transaction", {
  conn <- local_tag_db()

  result <- db_add_game_tag(
    conn,
    1L,
    "theme",
    "Exploration",
    category_source = "imported"
  )

  expect_identical(result$category_id, 2L)
  expect_identical(result$tag_id, 2L)
  expect_identical(
    DBI::dbGetQuery(
      conn,
      "SELECT category_name, category_source FROM categories WHERE category_id = 2"
    ),
    data.frame(category_name = "theme", category_source = "imported")
  )
  expect_identical(
    DBI::dbGetQuery(
      conn,
      "SELECT tag_name, category_id FROM tags WHERE tag_id = 2"
    ),
    data.frame(tag_name = "Exploration", category_id = 2L)
  )
})

test_that("a rejected submission resets the form and permits a correction", {
  conn <- local_tag_db()
  selected_game <- shiny::reactiveVal(1L)
  notifications <- list()
  shinyjs_messages <- list()

  testthat::local_mocked_bindings(
    showNotification = function(message, ...) {
      notifications[[length(notifications) + 1L]] <<- message
    }
  )
  testthat::local_mocked_bindings(
    reset = function(...) invisible(NULL),
    disable = function(id, ...) {
      shinyjs_messages[[length(shinyjs_messages) + 1L]] <<- id
    },
    enable = function(...) invisible(NULL),
    toggleState = function(id, condition, ...) {
      shinyjs_messages[[length(shinyjs_messages) + 1L]] <<- id
    },
    .package = "shinyjs"
  )

  shiny::testServer(
    mod_tags_server,
    args = list(
      pool = conn,
      gidb_id = selected_game
    ),
    {
      session$setInputs(add_tag = 1)
      session$setInputs(
        new_tag_category = "new-category",
        new_tag_name = "TBS",
        confirm_new_tag = 1
      )

      expect_identical(loc$form_game_id, 1L)
      session$flushReact()
      expect_identical(
        notifications,
        list(paste0(
          'Tag "TBS" already exists in category "genre". ',
          "Use that category or choose a different tag name."
        ))
      )
      expect_true("confirm_new_tag" %in% shinyjs_messages)
      expect_identical(
        DBI::dbGetQuery(conn, "SELECT count(*) AS n FROM games_tags_map")$n,
        0L
      )
      expect_identical(loc$form_game_id, 1L)

      session$setInputs(new_tag_name = "Strategy", confirm_new_tag = 2)

      expect_null(loc$form_game_id)
      expect_identical(
        DBI::dbGetQuery(conn, "SELECT gidb_id, tag_id FROM games_tags_map"),
        data.frame(gidb_id = 1L, tag_id = 2L)
      )
    }
  )
})

test_that("an already-added tag closes the form after warning", {
  conn <- local_tag_db()
  DBI::dbExecute(
    conn,
    "INSERT INTO games_tags_map (gidb_id, tag_id) VALUES (1, 1)"
  )
  selected_game <- shiny::reactiveVal(1L)
  notifications <- list()

  testthat::local_mocked_bindings(
    showNotification = function(message, ...) {
      notifications[[length(notifications) + 1L]] <<- message
    }
  )

  shiny::testServer(
    mod_tags_server,
    args = list(
      pool = conn,
      gidb_id = selected_game
    ),
    {
      session$setInputs(add_tag = 1)
      session$setInputs(
        new_tag_category = "genre",
        new_tag_name = "TBS",
        confirm_new_tag = 1
      )

      expect_null(loc$form_game_id)
      expect_identical(
        notifications,
        list('Tag "TBS" is already added to this game.')
      )
      expect_identical(
        DBI::dbGetQuery(conn, "SELECT count(*) AS n FROM games_tags_map")$n,
        1L
      )
    }
  )
})

test_that("the add-tag button requires a selected game", {
  expect_null(add_tag_button(NULL, "add_tag"))
  expect_null(add_tag_button(character(), "add_tag"))
  expect_null(add_tag_button(NA, "add_tag"))
  expect_null(add_tag_button("", "add_tag"))
  expect_match(
    as.character(add_tag_button(1L, "add_tag")),
    'aria-label="Add tag"',
    fixed = TRUE
  )
})

test_that("removing a tag requires confirmation for the selected game", {
  conn <- local_tag_db()
  DBI::dbExecute(
    conn,
    "INSERT INTO games_tags_map (gidb_id, tag_id) VALUES (1, 1)"
  )
  selected_game <- shiny::reactiveVal(1L)
  modals <- list()
  removed_modals <- 0L
  notifications <- list()

  testthat::local_mocked_bindings(
    showModal = function(ui, ...) {
      modals[[length(modals) + 1L]] <<- ui
    },
    removeModal = function(...) {
      removed_modals <<- removed_modals + 1L
    },
    showNotification = function(message, ...) {
      notifications[[length(notifications) + 1L]] <<- message
    }
  )

  shiny::testServer(
    mod_tags_server,
    args = list(pool = conn, gidb_id = selected_game),
    {
      session$setInputs(remove_tag = "1")
      expect_length(modals, 1)
      expect_match(as.character(modals[[1]]), "Remove ", fixed = TRUE)
      expect_identical(loc$remove_target$gidb_id, 1L)
      expect_identical(loc$remove_target$tag_id, 1L)
      expect_identical(
        DBI::dbGetQuery(conn, "SELECT count(*) AS n FROM games_tags_map")$n,
        1L
      )

      session$setInputs(confirm_remove_tag = 1)
      expect_null(loc$remove_target)
      expect_identical(
        DBI::dbGetQuery(conn, "SELECT count(*) AS n FROM games_tags_map")$n,
        0L
      )
      expect_identical(
        DBI::dbGetQuery(conn, "SELECT count(*) AS n FROM tags")$n,
        1L
      )
      expect_identical(removed_modals, 2L)
      expect_identical(notifications, list('Removed tag "TBS".'))
    }
  )
})

test_that("cancelling clears the pending removal without deleting", {
  conn <- local_tag_db()
  DBI::dbExecute(
    conn,
    "INSERT INTO games_tags_map (gidb_id, tag_id) VALUES (1, 1)"
  )
  selected_game <- shiny::reactiveVal(1L)

  testthat::local_mocked_bindings(showModal = function(...) invisible(NULL))

  shiny::testServer(
    mod_tags_server,
    args = list(pool = conn, gidb_id = selected_game),
    {
      session$setInputs(remove_tag = "1", cancel_remove_tag = 1)
      expect_null(loc$remove_target)

      session$setInputs(confirm_remove_tag = 1)
      expect_identical(
        DBI::dbGetQuery(conn, "SELECT count(*) AS n FROM games_tags_map")$n,
        1L
      )
    }
  )
})

test_that("changing games cancels pending tag removal", {
  conn <- local_tag_db()
  DBI::dbExecute(
    conn,
    "INSERT INTO games_tags_map (gidb_id, tag_id) VALUES (1, 1)"
  )
  selected_game <- shiny::reactiveVal(1L)

  testthat::local_mocked_bindings(
    showModal = function(...) invisible(NULL),
    removeModal = function(...) invisible(NULL)
  )

  shiny::testServer(
    mod_tags_server,
    args = list(pool = conn, gidb_id = selected_game),
    {
      session$setInputs(remove_tag = "1")
      expect_identical(loc$remove_target$gidb_id, 1L)

      selected_game(2L)
      session$flushReact()
      session$setInputs(confirm_remove_tag = 1)

      expect_null(loc$remove_target)
      expect_identical(
        DBI::dbGetQuery(conn, "SELECT gidb_id, tag_id FROM games_tags_map"),
        data.frame(gidb_id = 1L, tag_id = 1L)
      )
    }
  )
})

test_that("a stale or unknown tag selection cannot open a removal modal", {
  conn <- local_tag_db()
  selected_game <- shiny::reactiveVal(1L)
  modals <- list()

  testthat::local_mocked_bindings(
    showModal = function(ui, ...) {
      modals[[length(modals) + 1L]] <<- ui
    }
  )

  shiny::testServer(
    mod_tags_server,
    args = list(pool = conn, gidb_id = selected_game),
    {
      session$setInputs(remove_tag = "1")
      expect_length(modals, 0)
      expect_null(loc$remove_target)
      expect_identical(loc$refresh, 1L)
    }
  )
})

test_that("changing games discards the form and stale confirmations", {
  conn <- local_tag_db()
  selected_game <- shiny::reactiveVal(1L)

  shiny::testServer(
    mod_tags_server,
    args = list(
      pool = conn,
      gidb_id = selected_game
    ),
    {
      session$setInputs(add_tag = 1)
      expect_identical(loc$form_game_id, 1L)

      session$setInputs(
        new_tag_category = "genre",
        new_tag_name = "Strategy"
      )
      gidb_id(2L)
      session$flushReact()

      expect_null(loc$form_game_id)

      session$setInputs(confirm_new_tag = 1)
      expect_identical(
        DBI::dbGetQuery(conn, "SELECT count(*) AS n FROM games_tags_map")$n,
        0L
      )
    }
  )
})
