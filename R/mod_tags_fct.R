#' Group a game's tags by category and render removable tag pills
#'
#' @param tags A data frame with `tag_id`, `category_name`, and `tag_name`.
#' @param input_id Namespaced input receiving the selected tag ID.
#' @return A `shiny.tag.list` of category sections, or an empty-state message.
#' @noRd
grouped_tag_pills <- function(tags, input_id = NULL) {
  if (is.null(tags) || nrow(tags) == 0L) {
    return(span(class = "game-tags-empty", "No tags yet"))
  }

  categories <- tags$category_name
  categories[is.na(categories) | !nzchar(categories)] <- "Uncategorized"

  groups <- split(seq_len(nrow(tags)), categories)
  tagList(
    !!!purrr::imap(groups, function(rows, category) {
      div(
        class = "game-tag-category",
        span(class = "game-tag-category-name", category),
        div(
          class = "pill-wrap",
          !!!purrr::map(rows, function(row) {
            removable_tag_pill(
              tags$tag_id[row],
              tags$tag_name[row],
              input_id
            )
          })
        )
      )
    })
  )
}

#' Build a tag pill with an adjacent remove action
#'
#' @param tag_id Tag ID sent to `input_id` when the trash button is clicked.
#' @param tag_name Label shown in the pill.
#' @param input_id Namespaced input receiving the selected tag ID.
#' @noRd
removable_tag_pill <- function(tag_id, tag_name, input_id) {
  stopifnot(
    length(tag_id) == 1L,
    !is.na(tag_id),
    length(input_id) == 1L,
    !is.na(input_id)
  )

  label <- paste("Remove tag", tag_name)
  div(
    class = "game-tag-item",
    span(class = "preview-pill pill-tag", tag_name),
    tags$button(
      type = "button",
      class = "game-tag-remove",
      title = label,
      `aria-label` = label,
      `data-tag-id` = as.character(tag_id),
      onclick = sprintf(
        "Shiny.setInputValue('%s', this.dataset.tagId, {priority: 'event'});",
        input_id
      ),
      bsicons::bs_icon("trash")
    )
  )
}

#' Confirmation modal for removing a game-tag mapping
#'
#' @noRd
remove_tag_modal <- function(ns, tag_name) {
  modalDialog(
    title = "Remove tag?",
    p("Remove ", strong(tag_name), " from this game?"),
    p(
      class = "text-muted mb-0",
      "The shared tag and its other game associations will be kept."
    ),
    footer = tagList(
      actionButton(ns("confirm_remove_tag"), "Remove", class = "btn-danger"),
      tags$button(
        type = "button",
        class = "btn btn-default",
        `data-bs-dismiss` = "modal",
        `data-dismiss` = "modal",
        onclick = sprintf(
          "Shiny.setInputValue('%s', Math.random());",
          ns("cancel_remove_tag")
        ),
        "Cancel"
      )
    )
  )
}

#' Build an icon-only tag action button
#'
#' @noRd
tag_button <- function(
  input_id,
  icon,
  label,
  class = "btn-outline-secondary btn-sm",
  disabled = FALSE
) {
  button <- actionButton(
    inputId = input_id,
    label = NULL,
    icon = bsicons::bs_icon(icon),
    class = class,
    title = label,
    `aria-label` = label
  )
  if (disabled) shinyjs::disabled(button) else button
}

#' Render the add-tag button only for a selected game
#'
#' @param gidb_id Selected game ID; an empty select input supplies `""`.
#' @param input_id Namespaced button ID.
#' @return An action button, or `NULL` when no game is selected.
#' @noRd
add_tag_button <- function(gidb_id, input_id) {
  if (!nzchar(clean_tag_input(gidb_id))) {
    return(NULL)
  }
  tag_button(input_id, "plus-lg", "Add tag")
}

#' Build the form for adding a tag
#'
#' Both selectize inputs accept existing database values and newly typed values.
#' The tag input and confirmation button start disabled until a category and tag
#' have been entered.
#'
#' @param ns Namespace function of the tags module.
#' @param categories Character vector of existing category names.
#' @return A `shiny.tag.list` containing the new-tag form.
#' @noRd
new_tag_form <- function(ns, categories = character()) {
  selectize_options <- list(
    create = TRUE,
    placeholder = "Select or type a new value..."
  )

  bslib::layout_columns(
    col_widths = c(5, 5, 2),
    class = "align-items-end",
    selectizeInput(
      inputId = ns("new_tag_category"),
      label = "Category",
      choices = c("", categories),
      selected = "",
      multiple = FALSE,
      width = "100%",
      options = selectize_options
    ),
    shinyjs::disabled(selectizeInput(
      inputId = ns("new_tag_name"),
      label = "Tag",
      choices = character(),
      multiple = FALSE,
      width = "100%",
      options = selectize_options
    )),
    div(
      class = "d-flex gap-1 mb-3",
      tag_button(
        ns("confirm_new_tag"),
        "check-lg",
        "Confirm tag",
        "btn-primary btn-sm",
        disabled = TRUE
      ),
      tag_button(ns("cancel_new_tag"), "x-lg", "Cancel")
    )
  )
}

#' Normalize a value entered in a selectize input
#'
#' @param value A scalar input value, possibly `NULL` or missing.
#' @return A trimmed character string; empty for missing or non-scalar input.
#' @noRd
clean_tag_input <- function(value) {
  if (is.null(value) || length(value) != 1L || is.na(value)) {
    return("")
  }
  trimws(as.character(value))
}

tag_write_error <- function(message, class) {
  structure(
    class = c(class, "tag_write_error", "error", "condition"),
    list(message = message, call = NULL)
  )
}

#' Find an existing tag that can be linked to a game
#'
#' A tag can be reused only with its existing category and only once per game.
#'
#' @param conn Database connection used for the write transaction.
#' @param gidb_id Game receiving the tag.
#' @param tag_name Normalized tag name.
#' @param category_name Requested category.
#' @return The existing tag ID, or `NULL` when the tag name is new.
#' @noRd
db_find_valid_tag_id <- function(conn, gidb_id, tag_name, category_name) {
  tag <- DBI::dbGetQuery(
    conn,
    glue::glue_sql(
      "SELECT t.tag_id, t.tag_name, c.category_name, gtm.gidb_id
       FROM tags t
       LEFT JOIN categories c ON t.category_id = c.category_id
       LEFT JOIN games_tags_map gtm
         ON gtm.tag_id = t.tag_id AND gtm.gidb_id = {gidb_id}
       WHERE t.tag_name = {tag_name}",
      .con = conn
    )
  )
  if (nrow(tag) == 0L) {
    return(NULL)
  }

  existing_category <- tag$category_name
  if (!isTRUE(existing_category == category_name)) {
    location <- if (is.na(existing_category)) {
      ""
    } else {
      sprintf(" in category \"%s\"", existing_category)
    }
    stop(tag_write_error(
      sprintf(
        "Tag \"%s\" already exists%s. Use that category or choose a different tag name.",
        tag_name,
        location
      ),
      "tag_category_conflict"
    ))
  }

  if (!is.na(tag$gidb_id)) {
    stop(tag_write_error(
      sprintf("Tag \"%s\" is already added to this game.", tag_name),
      "tag_already_on_game"
    ))
  }

  tag$tag_id
}

#' Remove a tag from one game without deleting the shared tag
#'
#' @param pool Database pool connection.
#' @param gidb_id Game whose mapping should be removed.
#' @param tag_id Tag ID to remove from the game.
#' @return `TRUE` when a mapping was deleted, `FALSE` when it no longer exists.
#' @noRd
db_remove_game_tag <- function(pool, gidb_id, tag_id) {
  if (
    !nzchar(clean_tag_input(gidb_id)) ||
      !nzchar(clean_tag_input(tag_id))
  ) {
    stop("A game and tag are required.", call. = FALSE)
  }

  deleted <- DBI::dbExecute(
    pool,
    glue::glue_sql(
      "DELETE FROM games_tags_map
       WHERE gidb_id = {gidb_id} AND tag_id = {tag_id}",
      .con = pool
    )
  )
  deleted == 1L
}

#' Add a tag to a game, creating missing category/tag records
#'
#' All writes use the same transaction connection. An existing tag can be linked
#' to another game under its current category. Repeating a game/tag mapping or
#' changing an existing tag's category is rejected, rolling back partial writes.
#'
#' @param pool Database pool connection.
#' @param gidb_id Game to associate with the tag.
#' @param category_name Category name.
#' @param tag_name Tag name.
#' @param category_source Source used only when creating a category.
#' @return A one-row data frame containing the category, tag, and game ids.
#' @noRd
db_add_game_tag <- function(
  pool,
  gidb_id,
  category_name,
  tag_name,
  category_source = "custom"
) {
  category_name <- clean_tag_input(category_name)
  tag_name <- clean_tag_input(tag_name)
  category_source <- clean_tag_input(category_source)

  if (
    !nzchar(clean_tag_input(gidb_id)) ||
      any(!nzchar(c(category_name, tag_name, category_source)))
  ) {
    stop(
      "A game, category, tag, and category source are required.",
      call. = FALSE
    )
  }

  pool::poolWithTransaction(pool, function(conn) {
    # Check before inserting a new category, so a rejected mapping cannot leave
    # it behind. Unique constraints protect against concurrent submissions.
    tag_id <- db_find_valid_tag_id(conn, gidb_id, tag_name, category_name)

    category_query <- glue::glue_sql(
      "INSERT INTO categories (category_name, category_source)
       VALUES ({category_name}, {category_source})
       ON CONFLICT (category_name) DO NOTHING
       RETURNING category_id",
      .con = conn
    )
    category_id <- DBI::dbGetQuery(conn, category_query)$category_id

    if (length(category_id) == 0L) {
      category_id <- DBI::dbGetQuery(
        conn,
        glue::glue_sql(
          "SELECT category_id FROM categories
           WHERE category_name = {category_name}",
          .con = conn
        )
      )$category_id
    }
    category_id <- category_id[1]

    if (is.null(tag_id)) {
      tag_query <- glue::glue_sql(
        "INSERT INTO tags (tag_name, category_id)
         VALUES ({tag_name}, {category_id})
         RETURNING tag_id",
        .con = conn
      )
      tag_id <- DBI::dbGetQuery(conn, tag_query)$tag_id[1]
    }

    mapping_query <- glue::glue_sql(
      "INSERT INTO games_tags_map (gidb_id, tag_id)
       VALUES ({gidb_id}, {tag_id})",
      .con = conn
    )
    DBI::dbExecute(conn, mapping_query)

    data.frame(
      gidb_id = gidb_id,
      category_id = category_id,
      tag_id = tag_id
    )
  })
}
