print_question <- function (rnd, q) {
  q_row <- quiz %>% 
    filter(round == rnd & num == q)
  
  HTML(paste0("<p class='question'>", q_row$question,"</p>",
              "<img class='quarto-figure r-stretch quarto-figure-center' src='img/", q_row$img1,"'>",
       if (q_row$options != "") {
         paste0("<div class='fragment' data-fragment-index='0'><p>", q_row$options, "</p></div>")
       }))
  
}

recap_round <- function (rnd) {
  
  type <- rounds |> 
    filter(round == rnd) |> 
    pull("type")
  
  round_q <- quiz %>% 
    filter(round == rnd)
  
  if (type == "standard") {
    ol <- ""
    
    for (i in 1:nrow(round_q)) {
      q_row <- round_q %>% 
        filter(num == i)
      
      ol <- (paste0(
        ol,
        "<li><p class='question'>",
        gsub("...", "", q_row$question, fixed = TRUE),
        " ",
        gsub("<br/>", " ", q_row$options, fixed = TRUE),
        "</p></li>"))
    }
    
    HTML("<ol>", ol, "</ol>")
    
  } else if (type == "picture") {
    
    cols_needed <- ceiling(nrow(round_q) / 2)
    col_width <- floor(99 / cols_needed)
    
    row_1 <- ""
    row_2 <- ""
    
    for (i in 1:cols_needed) {
      row_1 <- paste0(
        row_1,
        '<td><img src="img/',
        round_q |> 
          filter(num == i) |> 
          pull("img1"),
        '"></td>'
      )
    }
    
    for (i in (cols_needed + 1):nrow(round_q)) {
      row_2 <- paste0(
        row_2,
        '<td><img src="img/',
        round_q |> 
          filter(num == i) |> 
          pull("img1"),
        '"></td>'
      )
    }
    
    table <- paste0('<table class="caption-top" style="width:99%;">',
      '<colgroup>',
      paste(rep(paste0('<col style="width: ', col_width,'%">'), cols_needed), collapse = ""),
      '</colgroup>',
      '<tbody>',
      '</tbody>',
      '<tr class="odd">',
      row_1,
      '</tr>',
      '<tr class="even">',
      row_2,
      '</tr>',
      '</table>')
    
    HTML(table)
    
  } else if (type == "music") {
    
    clips_per_col <- ceiling(nrow(round_q) / 2)
    
    clips <- ""
    
    for (i in 1:nrow(round_q)) {
      clips <- paste0(
        clips,
        '<p> SONG #',
        i,
        '</p><audio src="music/question_',
        i,
        '.mp3" controls></audio>',
        if (i == clips_per_col) '</td><td>'
      )
    }
    
    table <-
      paste0('<table class="caption-top">
        <colgroup>
          <col style="width: 50%">
          <col style="width: 50%">
        </colgroup>
        <tbody>
          <tr class="odd">
          <td>',
          clips,
          '</td>
          </tr>
        </tbody>
      </table>')
    
    HTML(table)
    
  }
  
  
}

print_answer <- function (rnd, q) {
  q_row <- quiz %>% 
    filter(round == rnd & num == q)
  
  HTML(paste0("<p></p>",
              "<img class='quarto-figure r-stretch quarto-figure-center' src='img/", q_row$img2,"'>"),
       "<p class='question'>", q_row$answer, "</p>",)
  
}

music_question <- function (q) {
  HTML(paste0('<audio src="music/question_', q, '.mp3" controls data-autoplay data-ignore>'))
}

round_name <- function (rnd) {
  rounds %>% 
    filter(round == rnd) %>% 
    pull(title) %>% 
    toupper()
}

print_scores <- function (scores, rnd) {
  
  scores_df <- if (rnd == 1) {
    scores |> 
      select(Name, Score = `Round 1`)
  } else {
    scores %>% 
      mutate(Score = rowSums(select(., `Round 1`:paste("Round", rnd)), na.rm = TRUE)) |> 
      select(Name, Score)
  }
  
  scores_df |> 
    arrange(desc(Score)) %>% 
    huxtable() %>% 
    set_bold(1:nrow(.), 2)
  
}
