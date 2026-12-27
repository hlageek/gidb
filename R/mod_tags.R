#' tags UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_tags_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("panel_tags_ui"), class = "game-tags-display"),
    uiOutput(ns("new_tag_ui"))
  )
}

#' tags Server Functions
#'
#' @noRd
mod_tags_server <- function(id, pool, gidb_id, category_source = "custom") {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    # A non-NULL form_game_id means the form is open for that game. This also
    # prevents a delayed confirmation from writing to a newly selected game.
    loc <- reactiveValues(
      form_game_id = NULL,
      remove_target = NULL,
      refresh = 0L
    )

    reset_tag_form <- function() {
      loc$form_game_id <- NULL
      shinyjs::reset("new_tag_ui")
    }

    update_tag_choices <- function(category) {
      has_category <- nzchar(category)
      choices <- if (has_category) {
        db_read_all_tags(pool, category = category)
      } else {
        character()
      }

      # Client-side choices preserve create=TRUE. A server-side selectize
      # options URL can discard a typed value in a dynamically rendered form.
      updateSelectizeInput(
        session,
        "new_tag_name",
        choices = choices,
        selected = character(),
        server = FALSE
      )
      if (has_category) {
        shinyjs::enable("new_tag_name")
      } else {
        shinyjs::disable("new_tag_name")
      }
      shinyjs::disable("confirm_new_tag")
    }

    observeEvent(gidb_id(), {
      reset_tag_form()
      loc$remove_target <- NULL
      removeModal()
    })

    output$panel_tags_ui <- renderUI({
      current_game <- gidb_id()
      loc$refresh
      req(current_game)

      tagList(
        div(
          class = "game-tags-list",
          grouped_tag_pills(
            db_read_game_tags(pool, current_game),
            input_id = ns("remove_tag")
          )
        ),
        add_tag_button(current_game, ns("add_tag"))
      )
    })

    output$new_tag_ui <- renderUI({
      req(!is.null(loc$form_game_id), identical(gidb_id(), loc$form_game_id))
      new_tag_form(ns, categories = db_read_all_categories(pool))
    })

    observeEvent(input$add_tag, {
      req(gidb_id())
      loc$form_game_id <- gidb_id()
    })

    # Always replace choices, including for a newly typed or cleared category.
    observeEvent(input$new_tag_category, {
      update_tag_choices(clean_tag_input(input$new_tag_category))
    })

    observeEvent(input$new_tag_name, {
      shinyjs::toggleState(
        "confirm_new_tag",
        condition = nzchar(clean_tag_input(input$new_tag_name))
      )
    })

    observeEvent(input$cancel_new_tag, reset_tag_form())

    observeEvent(input$confirm_new_tag, {
      req(!is.null(loc$form_game_id), identical(gidb_id(), loc$form_game_id))

      current_game <- loc$form_game_id
      category <- clean_tag_input(input$new_tag_category)
      tag_name <- clean_tag_input(input$new_tag_name)
      req(nzchar(category), nzchar(tag_name))

      result <- tryCatch(
        db_add_game_tag(
          pool = pool,
          gidb_id = current_game,
          category_name = category,
          tag_name = tag_name,
          category_source = category_source
        ),
        error = identity
      )

      if (inherits(result, "error")) {
        if (inherits(result, "tag_already_on_game")) {
          # The tag is already present, so there is nothing left to correct.
          reset_tag_form()
        } else {
          update_tag_choices(category)
        }
        showNotification(
          conditionMessage(result),
          type = if (inherits(result, "tag_write_error")) {
            "warning"
          } else {
            "error"
          },
          duration = 8
        )
        return()
      }

      reset_tag_form()
      loc$refresh <- loc$refresh + 1L
      showNotification(
        paste0("Added tag \"", tag_name, "\"."),
        type = "message"
      )
    })

    observeEvent(input$remove_tag, {
      current_game <- gidb_id()
      req(current_game)
      tag_id <- clean_tag_input(input$remove_tag)
      req(nzchar(tag_id))

      # Read the mapping by ID instead of trusting a tag name sent by the UI.
      game_tags <- db_read_game_tags(pool, current_game)
      target <- game_tags[
        as.character(game_tags$tag_id) == tag_id,
        ,
        drop = FALSE
      ]
      if (nrow(target) != 1L) {
        loc$refresh <- loc$refresh + 1L
        return()
      }

      loc$remove_target <- list(
        gidb_id = current_game,
        tag_id = target$tag_id,
        tag_name = target$tag_name
      )
      showModal(remove_tag_modal(ns, target$tag_name))
    })

    observeEvent(input$cancel_remove_tag, {
      loc$remove_target <- NULL
    })

    observeEvent(input$confirm_remove_tag, {
      target <- loc$remove_target
      req(!is.null(target), identical(gidb_id(), target$gidb_id))

      result <- tryCatch(
        db_remove_game_tag(pool, target$gidb_id, target$tag_id),
        error = identity
      )
      if (inherits(result, "error")) {
        showNotification(conditionMessage(result), type = "error", duration = 8)
        return()
      }

      loc$remove_target <- NULL
      removeModal()
      loc$refresh <- loc$refresh + 1L
      if (isTRUE(result)) {
        showNotification(
          paste0("Removed tag \"", target$tag_name, "\"."),
          type = "message"
        )
      } else {
        showNotification("The tag was already removed from this game.")
      }
    })
  })
}

## To be copied in the UI
# mod_tags_ui("tags_1")

## To be copied in the server
# mod_tags_server("tags_1")
