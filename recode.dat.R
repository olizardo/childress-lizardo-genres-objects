recode.dat <- function() {
  dat <- read_dta(here("dat", "genresobjects.dta")) |> 
    rename(
    Comedy = like_movies_genres_11,
    Drama = like_movies_genres_12,
    Documentary = like_movies_genres_13,
    Animation = like_movies_genres_14,
    Action_Adventure = like_movies_genres_15,
    SciFi_Fantasy = like_movies_genres_16,
    Horror = like_movies_genres_17,
    Crime = like_movies_genres_18,
    Musical = like_movies_genres_19,
    Romance = like_movies_genres_20,
    Thriller = like_movies_genres_21,
    International = like_movies_genres_22,
    Classic_Film = like_movies_genres_23,
    Big_Band = like_music_genres_21,
    Bluegrass = like_music_genres_22,
    Country = like_music_genres_23,
    Blues = like_music_genres_24,
    Musicals = like_music_genres_25,
    Classical = like_music_genres_26,
    Folk = like_music_genres_27,
    Gosgel = like_music_genres_28,
    Jazz = like_music_genres_29,
    Latin = like_music_genres_30,
    Easy = like_music_genres_31,
    New_Age = like_music_genres_32,
    Opera = like_music_genres_33,
    Rap = like_music_genres_34,
    Reggae = like_music_genres_35,
    Pop = like_music_genres_36,
    Rock = like_music_genres_37,
    Oldies = like_music_genres_38,
    Classic_Rock = like_music_genres_39,
    Metal = like_music_genres_40,
    TV_Comedy = like_tv_genres_11,
    TV_Drama = like_tv_genres_12,
    Reality_Shows = like_tv_genres_13,
    Game_Shows = like_tv_genres_14,
    TV_Action = like_tv_genres_15,
    TV_SciFi = like_tv_genres_16,
    TV_Horror = like_tv_genres_17,
    Talk_Shows = like_tv_genres_18,
    News = like_tv_genres_19,
    Sports = like_tv_genres_20,
    Lifestyle = like_tv_genres_21,
    TV_Documentary = like_tv_genres_22,
    Tech_Gaming = like_tv_genres_23
    ) |> 
      mutate(
        across(
        .cols = c(
          Comedy:Classic_Film, 
          Big_Band:Metal, 
          TV_Comedy:Tech_Gaming
        ), 
        .fns = ~case_when(
            .x < 3 ~ "Dislike",
            .x > 2 & .x < 6 ~ "Neutral",              
            .x > 5 ~ "Like",                                
        ),
        .names = "{.col}.f"         
        )
    ) |> 
    data.frame()
  return(dat)
}
