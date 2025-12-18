library(tcltk)

# Creates the main window
win <- tktoplevel()
tktitle(win) <- "Calculator"

# Global variable for expression
expr <- ""

# Display variable
display <- tclVar("0")

# Updates display
update_display <- function(value) {
    tclvalue(display) <- value
}

# Deals with button press
press <- function(value) {
    if (value == "=") {
        # Calculates result
        if (expr != "") {
            result <- tryCatch({
                eval(parse(text = expr))
            }, error = function(e) {
                return("Error")
            })
            update_display(as.character(result))
            expr <<- as.character(result)
        }
    } else if (value == "C") {
        # Clear
        expr <<- ""
        update_display("0")
    } else if (value == "←") {
        # Backspace
        if (nchar(expr) > 0) {
            expr <<- substr(expr, 1, nchar(expr) - 1)
            if (expr == "") {
                update_display("0")
            } else {
                update_display(expr)
            }
        }
    } else {
        # Append number or operator
        if (expr == "Error") {
            expr <<- ""
        }
        expr <<- paste0(expr, value)
        update_display(expr)
    }
}

# The screen where numbers show up
entry <- tkentry(win, textvariable = display, font = "Arial 20", 
                 width = 18, justify = "right", state = "readonly",
                 bg = "white", fg = "#111111")
tkgrid(entry, row = 0, column = 0, columnspan = 4, padx = 10, pady = 10, sticky = "ew")

# Colors!
col_num <- '#5C7A99'
col_op <- '#FF9F40'
col_eq <- '#4CAF50'
col_clear <- '#E57373'

# Button info (text, row, col, color)
buttons <- list(
    list("7", 1, 0, col_num), list("8", 1, 1, col_num), list("9", 1, 2, col_num), list("/", 1, 3, col_op),
    list("4", 2, 0, col_num), list("5", 2, 1, col_num), list("6", 2, 2, col_num), list("*", 2, 3, col_op),
    list("1", 3, 0, col_num), list("2", 3, 1, col_num), list("3", 3, 2, col_num), list("-", 3, 3, col_op),
    list("C", 4, 0, col_clear), list("0", 4, 1, col_num), list(".", 4, 2, col_num), list("+", 4, 3, col_op)
)

# Create buttons
for (i in seq_along(buttons)) {
    btn <- buttons[[i]]
    text <- btn[[1]]
    row <- btn[[2]]
    col <- btn[[3]]
    color <- btn[[4]]
    
    # Use local environment so theres no chaos when creating multiple buttons
    local({
        val <- text
        b <- tkbutton(win, text = val, width = 5, height = 2, 
                      font = "Arial 14", bg = color, fg = "white",
                      command = function() { press(val); invisible() })
        tkgrid(b, row = row, column = col, padx = 5, pady = 5)
    })
}

# Backspace
bs <- tkbutton(win, text = "←", width = 12, height = 2, 
               font = "Arial 14", bg = col_clear, fg = "white",
               command = function() { press("←"); invisible() })
tkgrid(bs, row = 5, column = 0, columnspan = 2, padx = 5, pady = 5, sticky = "ew")

# Equals 
eq <- tkbutton(win, text = "=", width = 12, height = 2, 
               font = "Arial 14", bg = col_eq, fg = "white",
               command = function() { press("="); invisible() })
tkgrid(eq, row = 5, column = 2, columnspan = 2, padx = 5, pady = 5, sticky = "ew")

# Keyboard input binding (looks inconvenient but is the most clear way imo)
tkbind(win, "<Key-0>", function() { press("0"); invisible() })
tkbind(win, "<Key-1>", function() { press("1"); invisible() })
tkbind(win, "<Key-2>", function() { press("2"); invisible() })
tkbind(win, "<Key-3>", function() { press("3"); invisible() })
tkbind(win, "<Key-4>", function() { press("4"); invisible() })
tkbind(win, "<Key-5>", function() { press("5"); invisible() })
tkbind(win, "<Key-6>", function() { press("6"); invisible() })
tkbind(win, "<Key-7>", function() { press("7"); invisible() })
tkbind(win, "<Key-8>", function() { press("8"); invisible() })
tkbind(win, "<Key-9>", function() { press("9"); invisible() })
tkbind(win, "<Key-period>", function() { press("."); invisible() })
tkbind(win, "<Key-plus>", function() { press("+"); invisible() })
tkbind(win, "<Key-minus>", function() { press("-"); invisible() })
tkbind(win, "<Key-asterisk>", function() { press("*"); invisible() })
tkbind(win, "<Key-slash>", function() { press("/"); invisible() })
tkbind(win, "<Return>", function() { press("="); invisible() })
tkbind(win, "<KP_Enter>", function() { press("="); invisible() })
tkbind(win, "<BackSpace>", function() { press("←"); invisible() })
tkbind(win, "<Escape>", function() { press("C"); invisible() })
tkbind(win, "<Delete>", function() { press("C"); invisible() })

# Run
tkwait.window(win)