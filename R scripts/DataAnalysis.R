#______________________________________________________________________________
# Loading and Preparing Data
#_______________________________________________________________________________

# 1. Load datasets
ginf <- read.csv("./data/ginf.csv", stringsAsFactors = FALSE)
events <- read.csv("./data/events.csv", stringsAsFactors = FALSE)

# 2. Compute match outcome from full-time goals
away_goals <- ginf$ftag

match_outcome <- ginf$fthg - ginf$ftag

match_outcomes <- data.frame(
  id_odsp = ginf$id_odsp,
  match_outcome = match_outcome,
  stringsAsFactors = FALSE
)

# 3. Sort events chronologically and keep only the 10 requested event columns (+ id_odsp for grouping)
events <- events[order(events$id_odsp, events$sort_order), ] #it is already ordered

event_cols <- c(
  "time", "event_type", "event_type2", "side", "shot_place",
  "location", "bodypart", "assist_method", "situation", "fast_break"
)

# Split events by match ID into a list of data.frames (each with the 10 columns)
events_by_match <- lapply(
  split(events[, event_cols, drop = FALSE], events$id_odsp),
  function(df) {
    rownames(df) <- NULL
    df
  }
)

# Keep only matches that exist in events_by_match
matched_ids <- intersect(match_outcomes$id_odsp, names(events_by_match))
outcomes_matched <- match_outcomes[match(matched_ids, match_outcomes$id_odsp), , drop = FALSE]

# 4. Build final data.frame with list-column `events`
match_events_df <- data.frame(
  id_odsp = matched_ids,
  match_outcome = outcomes_matched$match_outcome,
  stringsAsFactors = FALSE
)
match_events_df$events <- unname(events_by_match[matched_ids])

# Inspect structure and access the first match's events
str(match_events_df, max.level = 2)
head(match_events_df$events[[1]])



#_____________________________________________________________________________
# Visualization
#_____________________________________________________________________________

# Helper to attach match_outcome to each match's event data.frame inside match_events_df
unpack_home_events <- function(df) {
  long_list <- mapply(
    function(ev, outcome, mid) {
      if (is.null(ev) || nrow(ev) == 0) return(NULL)
      home_ev <- ev[!is.na(ev$side) & ev$side == 1, , drop = FALSE]
      if (nrow(home_ev) == 0) return(NULL)
      home_ev$id_odsp       <- mid
      home_ev$match_outcome <- as.numeric(outcome)
      home_ev
    },
    df$events, df$match_outcome, df$id_odsp,
    SIMPLIFY = FALSE
  )
  
  long_df <- do.call(rbind, long_list)
  rownames(long_df) <- NULL
  long_df
}
home_ev_long <- unpack_home_events(match_events_df)


# Match Outcome Distribution
outcome_num <- as.numeric(match_events_df$match_outcome)
rng <- range(outcome_num, na.rm = TRUE)
ticks <- seq(floor(rng[1]), ceiling(rng[2]), by = 1)

hist(
  outcome_num,
  breaks = seq(floor(rng[1]) - 0.5, ceiling(rng[2]) + 0.5, by = 1),
  main   = "Match Outcome Distribution (Home Goals - Away Goals)",
  xlab   = "Goal Difference (Home - Away)",
  ylab   = "Number of Matches",
  col    = "darkgreen",
  xaxt   = "n"
)
axis(1, at = ticks, labels = ticks, las = 2, cex.axis = 0.8)


# All Event types vs Match Outcome
all_event_types <- sort(unique(na.omit(home_ev_long$event_type)))

home_type_mat <- do.call(rbind, lapply(seq_len(nrow(match_events_df)), function(i) {
  ev <- match_events_df$events[[i]]
  sapply(all_event_types, function(et) {
    sum(ev$side == 1 & ev$event_type == et, na.rm = TRUE)
  })
}))

colnames(home_type_mat) <- paste0("home_type_", all_event_types)

home_type_df <- cbind(
  data.frame(match_outcome = as.numeric(match_events_df$match_outcome)),
  as.data.frame(home_type_mat)
)

n_types <- length(all_event_types)
ncols   <- 4
nrows   <- ceiling(n_types / ncols)

par(mfrow = c(nrows, ncols), mar = c(4, 4, 2.5, 1))
types = c("Attempt", "Corner", "Foul", "Yellow Card", "Second Yellow Card", "Red Card", 
          "Substitution", "Free Kick won", "Offside", "Handball", "Penalty Conceded")
for (type in all_event_types) {
  x_vals <- home_type_df[[paste0("home_type_", type)]]
  y_vals <- home_type_df$match_outcome
  
  ok <- !is.na(x_vals) & !is.na(y_vals) & is.finite(x_vals) & is.finite(y_vals)
  x_ok <- x_vals[ok]
  y_ok <- y_vals[ok]
  
  if (length(x_ok) > 1 && length(unique(x_ok)) > 1) {
    plot(
      x_ok, y_ok,
      main = paste("event_type =", types[type]),
      xlab = "Home Count / Match",
      ylab = "Goal Diff",
      pch  = 16, cex = 0.7, col = "darkgreen"
    )
    abline(lm(y_ok ~ x_ok), col = "red", lwd = 1.5)
    abline(h = 0, lty = 3, col = "gray")
  }
}
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)


# Event Timing effect on match outcome
par(mfrow = c(1, 3))

# A. Home substitution timing vs. match outcome
home_subs <- subset(home_ev_long, event_type == 7 & !is.na(time) & !is.na(match_outcome))
plot(
  home_subs$time, home_subs$match_outcome,
  main = "Home Substitution Minute vs. Outcome",
  xlab = "Home Substitution Minute",
  ylab = "Goal Difference (Home - Away)",
  pch  = 16, col = "darkgreen"
)
abline(lm(match_outcome ~ time, data = home_subs), col = "red", lwd = 2)
abline(h = 0, v = 45, lty = 2, col = "gray")

# B. Home red card timing vs. match outcome
home_reds <- subset(home_ev_long, event_type == 6 & !is.na(time) & !is.na(match_outcome))
if (nrow(home_reds) > 0) {
  plot(
    home_reds$time, home_reds$match_outcome,
    main = "Home Red Card Minute vs. Outcome",
    xlab = "Home Red Card Minute",
    ylab = "Goal Difference (Home - Away)",
    pch  = 16, col = "darkgreen"
  )
  abline(lm(match_outcome ~ time, data = home_reds), col = "red", lwd = 2)
  abline(h = 0, v = 45, lty = 2, col = "gray")
}

# C. Home second yellow card timing vs. match outcome
home_second_yellows <- subset(home_ev_long, event_type == 5 & !is.na(time) & !is.na(match_outcome))
if (nrow(home_second_yellows) > 0) {
  plot(
    home_second_yellows$time, home_second_yellows$match_outcome,
    main = "Home Second Yellow Card Minute vs. Outcome",
    xlab = "Home Second Yellow Card Minute",
    ylab = "Goal Difference (Home - Away)",
    pch  = 16, col = "darkgreen"
  )
  abline(lm(match_outcome ~ time, data = home_reds), col = "red", lwd = 2)
  abline(h = 0, v = 45, lty = 2, col = "gray")
}

par(mfrow = c(1, 1))


# Card Difference, Shot Difference and Shot locations vs Match Outcome
home_summary_df <- do.call(rbind, lapply(seq_len(nrow(match_events_df)), function(i) {
  ev <- match_events_df$events[[i]]
  is_home <- !is.na(ev$side) & ev$side == 1
  
  data.frame(
    match_outcome = as.numeric(match_events_df$match_outcome[i]),
    home_shots    = sum(is_home & ev$event_type == 1, na.rm = TRUE),
    home_cards    = sum(is_home & ev$event_type %in% c(4, 5, 6), na.rm = TRUE),
    stringsAsFactors = FALSE
  )
}))

all_home_locs <- sort(unique(na.omit(home_ev_long$location[home_ev_long$event_type == 1])))
home_loc_mat <- do.call(rbind, lapply(seq_len(nrow(match_events_df)), function(i) {
  ev <- match_events_df$events[[i]]
  is_home_shot <- !is.na(ev$side) & ev$side == 1 & ev$event_type == 1
  sapply(all_home_locs, function(loc) {
    sum(is_home_shot & ev$location == loc, na.rm = TRUE)
  })
}))
colnames(home_loc_mat) <- paste0("home_loc_", all_home_locs)
home_loc_df <- cbind(home_summary_df, as.data.frame(home_loc_mat))

par(mfrow = c(1, 3))

# A. Home cards vs. match outcome
ok_c <- !is.na(home_summary_df$home_cards) & !is.na(home_summary_df$match_outcome)
plot(
  home_summary_df$home_cards[ok_c], home_summary_df$match_outcome[ok_c],
  main = "Home Cards vs. Goal Diff",
  xlab = "Home Cards",
  ylab = "Goal Difference (Home - Away)",
  pch  = 16, col = "darkgreen"
)
abline(lm(match_outcome ~ home_cards, data = home_summary_df[ok_c, ]), col = "red", lwd = 2)
abline(h = 0, lty = 2, col = "gray")

# B. Home shots vs. match outcome
ok_s <- !is.na(home_summary_df$home_shots) & !is.na(home_summary_df$match_outcome)
plot(
  home_summary_df$home_shots[ok_s], home_summary_df$match_outcome[ok_s],
  main = "Home Shots vs. Goal Diff",
  xlab = "Home Shots",
  ylab = "Goal Difference (Home - Away)",
  pch  = 16, col = "darkgreen"
)
abline(lm(match_outcome ~ home_shots, data = home_summary_df[ok_s, ]), col = "red", lwd = 2)
abline(h = 0, lty = 2, col = "gray")

# C. Correlation of Home Shot Count by Location with Goal Diff
home_loc_corrs <- sapply(all_home_locs, function(loc) {
  x_v <- home_loc_df[[paste0("home_loc_", loc)]]
  y_v <- home_loc_df$match_outcome
  ok  <- !is.na(x_v) & !is.na(y_v) & is.finite(x_v) & is.finite(y_v)
  if (sum(ok) > 2 && length(unique(x_v[ok])) > 1) cor(x_v[ok], y_v[ok]) else NA_real_
})
names(home_loc_corrs) <- paste0("Loc ", all_home_locs)

barplot(
  home_loc_corrs,
  main = "Corr(Home Shots by Loc, Goal Diff)",
  xlab = "Shot Location",
  ylab = "Correlation with Goal Diff",
  las  = 2, cex.names = 0.8,
  col  = "darkgreen"
)
abline(h = 0, lty = 2)

par(mfrow = c(1, 1))



#______________________________________________________________________________
# Model Training
#_______________________________________________________________________________

# ==============================================================================
# 1. Build Richer Home - Away Feature Matrix
# ==============================================================================
include_goal_col <- FALSE  # FALSE = predict goal diff from non-goal match events

all_event_types <- sort(unique(na.omit(unlist(lapply(match_events_df$events, function(ev) {
  if (is.null(ev) || nrow(ev) == 0) NULL else ev$event_type
})))))

# Shot sub-codes (when event_type == 1)
shot_places <- sort(unique(na.omit(unlist(lapply(match_events_df$events, function(ev) {
  if (is.null(ev) || nrow(ev) == 0) NULL else ev$shot_place[ev$event_type == 1]
})))))

shot_situations <- sort(unique(na.omit(unlist(lapply(match_events_df$events, function(ev) {
  if (is.null(ev) || nrow(ev) == 0) NULL else ev$situation[ev$event_type == 1]
})))))

# Key high-signal shot locations (box / six-yard / penalty vs outside)
shot_locs <- sort(unique(na.omit(unlist(lapply(match_events_df$events, function(ev) {
  if (is.null(ev) || nrow(ev) == 0) NULL else ev$location[ev$event_type == 1]
})))))

build_match_features <- function(ev) {
  if (is.null(ev) || nrow(ev) == 0) {
    n_cols <- length(all_event_types) + length(shot_places) +
      length(shot_situations) + length(shot_locs) + 2L
    return(rep(0, n_cols))
  }
  
  is_h <- !is.na(ev$side) & ev$side == 1
  is_a <- !is.na(ev$side) & ev$side == 2
  
  # 1. Event type counts (Home - Away)
  f_types <- sapply(all_event_types, function(et) {
    sum(is_h & ev$event_type == et, na.rm = TRUE) -
      sum(is_a & ev$event_type == et, na.rm = TRUE)
  })
  
  # 2. Shot placement counts (Home - Away) -> e.g., on-target vs off-target vs blocked
  is_shot <- !is.na(ev$event_type) & ev$event_type == 1
  f_places <- sapply(shot_places, function(sp) {
    sum(is_h & is_shot & ev$shot_place == sp, na.rm = TRUE) -
      sum(is_a & is_shot & ev$shot_place == sp, na.rm = TRUE)
  })
  
  # 3. Shot situation counts (Home - Away) -> open play, set piece, corner, counter
  f_sits <- sapply(shot_situations, function(st) {
    sum(is_h & is_shot & ev$situation == st, na.rm = TRUE) -
      sum(is_a & is_shot & ev$situation == st, na.rm = TRUE)
  })
  
  # 4. Shot location counts (Home - Away)
  f_locs <- sapply(shot_locs, function(lc) {
    sum(is_h & is_shot & ev$location == lc, na.rm = TRUE) -
      sum(is_a & is_shot & ev$location == lc, na.rm = TRUE)
  })
  
  # 5. Fast-break / big-chance indicator & optional goal flag
  f_fast <- sum(is_h & ev$fast_break == 1, na.rm = TRUE) -
    sum(is_a & ev$fast_break == 1, na.rm = TRUE)
  
  f_goal <- if (include_goal_col && "is_goal" %in% names(ev)) {
    sum(is_h & ev$is_goal == 1, na.rm = TRUE) -
      sum(is_a & ev$is_goal == 1, na.rm = TRUE)
  } else {
    0
  }
  
  c(f_types, f_places, f_sits, f_locs, f_fast, f_goal)
}

feat_mat <- do.call(rbind, lapply(match_events_df$events, build_match_features))
colnames(feat_mat) <- c(
  paste0("diff_type_", all_event_types),
  paste0("diff_place_", shot_places),
  paste0("diff_sit_", shot_situations),
  paste0("diff_loc_", shot_locs),
  "diff_fast_break",
  "diff_is_goal"
)

if (!include_goal_col) {
  feat_mat <- feat_mat[, colnames(feat_mat) != "diff_is_goal", drop = FALSE]
}

y_num <- as.numeric(match_events_df$match_outcome)
valid <- !is.na(y_num) & is.finite(y_num) &
  apply(feat_mat, 1, function(r) all(is.finite(r)))

X_raw <- as.matrix(feat_mat[valid, , drop = FALSE])
y_num <- y_num[valid]

to_3class <- function(val, tau_neg = -0.5, tau_pos = 0.5) {
  ifelse(val < tau_neg, -1L, ifelse(val > tau_pos, 1L, 0L))
}

y_actual_3c <- ifelse(y_num < 0, -1L, ifelse(y_num > 0, 1L, 0L))

# ==============================================================================
# 2. Train / Validation / Test Split (60% / 20% / 20%) + Standardization
# ==============================================================================
set.seed(233)
n   <- nrow(X_raw)
idx <- sample(seq_len(n))

n_train <- floor(0.60 * n)
n_val   <- floor(0.20 * n)

tr_idx <- idx[seq_len(n_train)]
va_idx <- idx[(n_train + 1):(n_train + n_val)]
te_idx <- idx[(n_train + n_val + 1):n]

x_mean <- apply(X_raw[tr_idx, , drop = FALSE], 2, mean)
x_sd   <- apply(X_raw[tr_idx, , drop = FALSE], 2, sd)
x_sd[x_sd == 0] <- 1

scale_x <- function(M) sweep(sweep(M, 2, x_mean, "-"), 2, x_sd, "/")

X_tr <- scale_x(X_raw[tr_idx, , drop = FALSE])
X_va <- scale_x(X_raw[va_idx, , drop = FALSE])
X_te <- scale_x(X_raw[te_idx, , drop = FALSE])

y_tr <- y_num[tr_idx]; y_va <- y_num[va_idx]; y_te <- y_num[te_idx]
c_tr <- y_actual_3c[tr_idx]; c_va <- y_actual_3c[va_idx]; c_te <- y_actual_3c[te_idx]

# ==============================================================================
# 3. Step-by-Step Numeric Training (L2-Regularized Gradient Descent)
# ==============================================================================
# Small L2 penalty (lambda) prevents overfitting across the expanded feature set
w       <- rep(0, ncol(X_tr))
b0      <- 0
lr      <- 0.03
lambda  <- 0.05
n_steps <- 200

cat("=== Step 1: Numeric Goal-Difference Training ===\n")
for (step in seq_len(n_steps)) {
  pred_tr <- as.vector(b0 + X_tr %*% w)
  err_tr  <- pred_tr - y_tr
  
  grad_b0 <- mean(err_tr)
  grad_w  <- (as.vector(t(X_tr) %*% err_tr) / length(y_tr)) + lambda * w
  
  b0 <- b0 - lr * grad_b0
  w  <- w  - lr * grad_w
  
  upd_tr  <- as.vector(b0 + X_tr %*% w)
  rmse_tr <- sqrt(mean((upd_tr - y_tr)^2))
  mae_tr  <- mean(abs(upd_tr - y_tr))
  acc_tr  <- mean(to_3class(upd_tr, -0.5, 0.5) == c_tr)
  
  if (step == 1 || step %% 20 == 0 || step == n_steps) {
    cat(sprintf(
      "Step %3d | Train RMSE: %.4f | Train MAE: %.4f | 3-Class Acc (+/-0.5): %.4f\n",
      step, rmse_tr, mae_tr, acc_tr
    ))
  }
}

pred_va_num <- as.vector(b0 + X_va %*% w)
cat(sprintf(
  "Validation Numeric -> RMSE: %.4f | MAE: %.4f\n\n",
  sqrt(mean((pred_va_num - y_va)^2)),
  mean(abs(pred_va_num - y_va))
))

# ==============================================================================
# 4. Learn Negative & Positive Draw Cutoffs via Macro-F1 + Accuracy
# ==============================================================================
calc_macro_f1 <- function(pred_cls, true_cls) {
  classes <- c(-1L, 0L, 1L)
  f1s <- sapply(classes, function(cl) {
    tp <- sum(pred_cls == cl & true_cls == cl)
    fp <- sum(pred_cls == cl & true_cls != cl)
    fn <- sum(pred_cls != cl & true_cls == cl)
    if ((2 * tp + fp + fn) == 0) return(0)
    (2 * tp) / (2 * tp + fp + fn)
  })
  mean(f1s)
}

neg_grid <- seq(-1.50, -0.02, by = 0.02)
pos_grid <- seq(0.02,   1.50, by = 0.02)

best_score   <- -1
best_acc     <- -1
best_tau_neg <- -0.5
best_tau_pos <-  0.5
iter_num     <- 0

cat("=== Step 2: Learning Draw Cutoffs [tau_neg, tau_pos] (Macro-F1 Objective) ===\n")
for (t_neg in neg_grid) {
  for (t_pos in pos_grid) {
    iter_num <- iter_num + 1
    va_cls   <- to_3class(pred_va_num, tau_neg = t_neg, tau_pos = t_pos)
    va_acc   <- mean(va_cls == c_va)
    va_mf1   <- calc_macro_f1(va_cls, c_va)
    
    if (va_mf1 > best_score) {
      best_score   <- va_mf1
      best_acc     <- va_acc
      best_tau_neg <- t_neg
      best_tau_pos <- t_pos
      cat(sprintf(
        "Search #%4d | Val Macro-F1: %.4f | Val Acc: %.4f | tau_neg: %.2f | tau_pos: %.2f\n",
        iter_num, best_score, best_acc, best_tau_neg, best_tau_pos
      ))
    }
  }
}

cat(sprintf(
  "\nLearned Draw Band: [%.2f, %.2f] | Val Macro-F1: %.4f | Val Acc: %.4f\n\n",
  best_tau_neg, best_tau_pos, best_score, best_acc
))

# ==============================================================================
# 5. Final Evaluation on Held-Out Test Set
# ==============================================================================
pred_te_num <- as.vector(b0 + X_te %*% w)
test_rmse   <- sqrt(mean((pred_te_num - y_te)^2))
test_mae    <- mean(abs(pred_te_num - y_te))

pred_te_cls <- to_3class(pred_te_num, tau_neg = best_tau_neg, tau_pos = best_tau_pos)
test_acc    <- mean(pred_te_cls == c_te)
test_mf1    <- calc_macro_f1(pred_te_cls, c_te)

cat("=== Step 3: Test Set Performance ===\n")
cat(sprintf(
  "Test RMSE: %.4f | Test MAE: %.4f | Test 3-Class Acc: %.4f | Test Macro-F1: %.4f\n\n",
  test_rmse, test_mae, test_acc, test_mf1
))

cm <- table(Predicted = pred_te_cls, Actual = c_te)
print(cm)

# Per-class recall (how many actual Away / Draw / Home outcomes were caught)
cat("\nPer-Class Recall (Test):\n")
for (cl in c("-1", "0", "1")) {
  if (cl %in% colnames(cm)) {
    rec <- cm[cl, cl] / sum(cm[, cl])
    cat(sprintf("  Class %2s: %.2f%% (%d / %d)\n", cl, 100 * rec, cm[cl, cl], sum(cm[, cl])))
  }
}