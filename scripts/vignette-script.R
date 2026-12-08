library(tidyverse)

# Methodology Example: Estimating natural blackjack probability
set.seed(123)
deck <- rep(c(2:9, 10, 10, 10, 10, 11), times = 4)   
# 52 cards, aces counted as 11

is_natural <- function() sum(sample(deck, 2)) == 21  
# two aces = 22, so not counted

n <- 100000
p_hat <- mean(replicate(n, is_natural()))
se <- sqrt(p_hat * (1 - p_hat) / n)

c(estimate = p_hat, lower = p_hat - 1.96 * se, upper = p_hat + 1.96 * se,
  exact = 4 * 16 / choose(52, 2))

# Example 1: Monte Carlo Estimation

# Generate the full deck (shoe)
generate_shoe <- function(decks = 8){
  one_deck <- c(rep(c("A", 2:9), 4), rep(10, 16))
  return(rep(one_deck, decks))
}

# Generate value of a single card
card_value <- function(card){
  values = c("2" = 2, "3" = 3, "4" = 4, "5" = 5, "6" = 6, "7" = 7, "8" = 8, "9" = 9, "10" = 10, "A" = 11)
  return(values[card])
}

# Calculate hand value
# Input: current hand (all drawn cards)
# Output: Hand value
hand_value <- function(hand){
  total = sum(sapply(hand, card_value))
  num_aces = length(which(hand == "A"))
  while(total > 21 && num_aces > 0){ # Treat aces as 11 unless absolutely needed to
    total = total - 10
    num_aces = num_aces - 1
  }
  return(total)
}

# Determine if the hand is soft (has an ace treated as an 11)
is_soft_hand <- function(hand){
  total = sum(sapply(hand, card_value))
  num_aces = length(which(hand == "A"))
  while (total > 21 && num_aces > 0){
    # Treat aces as 11 unless absolutely needed to
    total = total - 10
    num_aces = num_aces - 1
  }
  soft = num_aces > 0 # There is at least 1 ace that is worth 11
  return(soft)
  
}

# Return 1 card from deck, remove it from the deck
draw_card <- function(shoe){
  message("Drawing Card")
  index <- sample(length(shoe), 1)
  card <- shoe[index]
  shoe <<- shoe[-index] # remove drawn card from deck
  return(card)
}

# Simulate 1 round of blackjack
blackjack_round <- function(){
  if(exists("shoe", envir = .GlobalEnv) == F || length(shoe) <= 104){ # Check if shoe exists or if there are less than 2 decks worth of cards remaining
    shoe <<- generate_shoe(decks = 8)
  }
  # Create hands
  player_hand = c()
  dealer_hand = c()
  
  # Deal initial hand
  for(i in 1:2){
    player_hand <- c(player_hand, draw_card(shoe))
    dealer_hand <- c(dealer_hand, draw_card(shoe))
  }
  dealer_upcard_value <- card_value(dealer_hand[2])
  
  # Check if either player has blackjack
  if(hand_value(dealer_hand) == 21){
    if(hand_value(player_hand) == 21){
      message("Both players have blackjack")
      return(0) # both players have blackjack
    }
    else{
      message("Dealer has blackjack")
      return(-1) # only dealer has blackjack
    }
  }
  if(hand_value(player_hand) == 21){
    message("Player has blackjack")
    return(1.5) # only player has blackjack
  }
  
  # Player's Turn
  while(TRUE){ # Keep hitting until a stand condition is met
    if(is_soft_hand(player_hand)){ # soft hand
      if(hand_value(player_hand) <= 17){ # hit on soft 17 or lower
        player_hand <- c(player_hand, draw_card(shoe))
      }
      else if(hand_value(player_hand) >= 19){ # stand on soft 19 or higher
        break
      }
      else if(dealer_upcard_value >= 9){ # hit on soft 18 with dealer upcard 9, 10, A
        player_hand <- c(player_hand, draw_card(shoe))
      }
      else{ # stand on soft 18 with dealer upcard below 9
        break
      }
    }
    else{ # hard hand
      if(hand_value(player_hand) <= 11){ # hit on 11 or below
        player_hand <- c(player_hand, draw_card(shoe))
      }
      else if(hand_value(player_hand) >= 17){ # stand on hard 17 or above
        break
      }
      else if(hand_value(player_hand) >= 13 && hand_value(player_hand) <= 16){ # hand value is 13-16
        if(dealer_upcard_value >= 7){ # hit if dealer upcard is 7 or more
          player_hand <- c(player_hand, draw_card(shoe))
        }
        else{
          break
        }
      }
      else{ # hand value is 12
        if(dealer_upcard_value %in% 4:6){
          break
        }
        else{
          player_hand <- c(player_hand, draw_card(shoe))
        }
      }
    }
    if(hand_value(player_hand) > 21){ # check if player busts
      message("Player busts")
      return(-1) 
    }
  }
  
  # Dealer's Turn (hit if 16 or lower, stand if 17 or higher)
  while(hand_value(dealer_hand) <= 16){
    dealer_hand <- c(dealer_hand, draw_card(shoe))
    if(hand_value(dealer_hand) > 21){ # check if dealer busts
      message("Dealer busts")
      return(1)
    }
  }
  
  # Play is complete, determine who wins
  if(hand_value(player_hand) > hand_value(dealer_hand)){
    message("Player wins")
    return(1)
  }
  else if(hand_value(player_hand) < hand_value(dealer_hand)){
    message("Dealer wins")
    return(-1)
  }
  else{ # tie
    message("Tie hands")
    return(0)
  }
}

set.seed(12192005)
outcomes <- c()
for(i in 1:10000){
  outcomes <- c(outcomes, blackjack_round()) 
}

data.frame(win_rate = mean(outcomes > 0), tie_rate = mean(outcomes == 0), loss_rate = mean(outcomes < 0), expected_value = mean(outcomes))
convergence <- data.frame(trial = 1:length(outcomes), edge = cumsum(outcomes) / seq_along(outcomes))
ggplot(convergence, aes(x = trial, y = edge)) + geom_line() + labs(x = "Trial #", y = "Expected Return Estimate") # see the convergence of the player's expected value

# Example 2: Recreating a Hit/Stand Strategy Chart
set.seed(0)

deck <- c(2, 3, 4, 5, 6, 7, 8, 9, 10, 10, 10, 10, 11)

draw_card <- function() {
  sample(deck, 1)
}

hand_value <- function(hand) {
  total <- sum(hand)
  aces <- sum(hand == 11)
  while (total > 21 && aces > 0) {  # only counts an ace as 1 when needed
    total <- total - 10
    aces <- aces - 1
  }
  total
}

starting_hand <- function(total, soft) {
  if (soft) return (c(11, total - 11))
  if (total <= 11) return(c(2, total - 2))
  c(10, total - 10)
}

play_hand <- function(player_hand, upcard, action) {
  # 1 = win, 0 = tie, -1 = loss
  dealer_hand <- c(upcard, draw_card())
  # assume the dealer already checked for blackjack
  while (hand_value(dealer_hand) == 21) {   
    dealer_hand[2] <- draw_card()
  }
  
  # player's turn: stand or hit once then stand
  if (action == 'hit') {
    player_hand <- c(player_hand, draw_card())
    if (hand_value(player_hand) > 21) return(-1)
  }
  
  # dealer's turn: hit on 16 or below, stand on 17 or above
  while (hand_value(dealer_hand) <= 16) {
    dealer_hand <- c(dealer_hand, draw_card())
  }
  if (hand_value(dealer_hand) > 21) return(1)
  
  
  player <- hand_value(player_hand)
  dealer <- hand_value(dealer_hand)
  if (player > dealer) return(1)
  if (player < dealer) return(-1)
  0
}

N <- 5000   # hands per (hand, upcard, action)
UPCARDS <- c(2, 3, 4, 5, 6, 7, 8, 9, 10, 11)
HANDS <- bind_rows(tibble(total = 8:20, soft = FALSE), 
                   tibble(total = 13:20, soft = TRUE))

rows <- list()
for (k in seq_len(nrow(HANDS))) {
  total <- HANDS$total[k]
  soft <- HANDS$soft[k]
  hand <- starting_hand(total, soft)
  label <- paste(ifelse(soft, 'soft', 'hard'), total)
  for (upcard in UPCARDS) {
    for (action in c('hit', 'stand')) {
      result <- replicate(N, play_hand(hand, upcard, action))
      rows[[length(rows) + 1]] <- tibble(
        hand = label, total = total, soft = soft, 
        upcard = upcard, action = action, result = result)
    }
  }
}

sims <- bind_rows(rows)

summary <- sims %>%
  group_by(hand, total, soft, upcard, action) %>%
  summarise(win_rate = mean(result == 1), 
            expected_value = mean(result), 
            .groups = 'drop')

ev <- summary %>%
  select(-win_rate) %>%
  pivot_wider(names_from = action, values_from = expected_value) %>%
  mutate(best = ifelse(hit > stand, 'H', 'S'))
head(summary, 10)

ev %>%
  mutate(type = ifelse(soft, 'Soft totals', 'Hard totals'), 
         upcard = factor(upcard, levels = UPCARDS, 
                         labels = c('2', '3', '4', '5', '6', 
                                    '7', '8', '9', '10', 'A'))) %>%
  ggplot(aes(x = upcard, y = factor(total), fill = best)) + 
  geom_tile(color = 'white') + 
  geom_text(aes(label = best)) + 
  facet_wrap(~type, scales = 'free_y') + 
  labs(x = 'Dealer upcard', y = 'Player total', fill = 'Best action')