data("alpha_sim_data")

# 计算收益率
alpha_sim_data <- alpha_sim_data %>%
  group_by(code) %>%
  arrange(date, .by_group = TRUE) %>%
  mutate(returns = c(NA, diff(log(adjusted)))) %>%
  ungroup()

# 计算 Alpha #001
result <- add_alpha001(alpha_sim_data,
  close_col = "adjusted",
  returns_col = "returns",
  append = TRUE,
  output = "tibble"
)

# 查看结果
result %>%
  select(code, date, alpha001) %>%
  head(10)


# 2. 计算 Alpha #002（直接使用原始 close, open, volume）
result002 <- add_alpha002(alpha_sim_data,
  volume_col = "volume",
  close_col = "close", # 使用未复权收盘价
  open_col = "open",
  append = TRUE,
  output = "tibble"
)

# 3. 查看 Alpha #002 因子值的前几行
result002 %>%
  select(code, date, alpha002) %>%
  tail(10)


# 3. 计算 Alpha #003（使用 open 和 volume）
result003 <- add_alpha003(alpha_sim_data,
  open_col = "open",
  volume_col = "volume",
  append = TRUE,
  output = "tibble"
)

# 3. 查看 Alpha #003 因子值的前几行
result003 %>%
  select(code, date, alpha003) %>%
  tail(10)


# 4. 计算 Alpha #004（使用 low）
result004 <- add_alpha004(result003, # 在上一步结果基础上追加
  low_col = "low",
  append = TRUE,
  output = "tibble"
)

# 3. 查看 Alpha #003 因子值的前几行
result004 %>%
  select(code, date, alpha004) %>%
  tail(10)


# 5. 计算 Alpha #005（使用 open, vwap, close）
result005 <- add_alpha005(result004,
  open_col = "open",
  vwap_col = "vwap",
  close_col = "close",
  append = TRUE,
  output = "tibble"
)


# 3. 查看 Alpha #003 因子值的前几行
result005 %>%
  select(code, date, alpha005) %>%
  tail(10)

# 6. 计算 Alpha #006（使用 open, volume）
result006 <- add_alpha006(result005,
  open_col = "open",
  volume_col = "volume",
  append = TRUE,
  output = "tibble"
)

# 3. 查看 Alpha #003 因子值的前几行
result006 %>%
  select(code, date, alpha006) %>%
  tail(10)



# 先计算 adv_20 并追加到 result006
result006 <- adv(result006, n = 20, append = TRUE, output = "tibble")

# 现在 result006 中已经包含列 adv_20
# 计算 Alpha #007，指定 adv20_col = "adv_20"
result007 <- add_alpha007(result006,
  adv20_col = "adv_20", # 注意列名改为 adv_20
  volume_col = "volume",
  close_col = "close",
  append = TRUE,
  output = "tibble"
)

result007 %>%
  select(code, date, alpha007) %>%
  tail(10)
