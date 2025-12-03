# RFM аналіз

# Встановлюємо та імпортуємо бібліотеки:

#install.packages('ggplot2')
#install.packages('dplyr')
#install.packages('lubridate')
#install.packages('caTools')
#install.packages('class')
#install.packages('tidyr')
#install.packages('scales')

library(ggplot2)
library(dplyr)
library(lubridate)
library(caTools)
library(class)
library(tidyr)
library(scales)

# Читаємо вхідний CSV файл
data <- read.csv("RFMcsv.csv", sep = ";")

head(data)
str(data)
summary(data)

# Конвертуємо дату у формат POSIXct для коректної роботи з нею
data$order_datetime <- as.POSIXct(data$order_datetime, format = "%d.%m.%Y %H:%M")

# Обчислюємо дату останнього замовлення в усьому наборі даних
max_date <- max(data$order_datetime, na.rm = TRUE)

# Групуємо по user_id і розраховуємо last_order, frequency, monetary
rfm_values <- data %>%
  group_by(user_id) %>%
  summarise(
    last_order = max(order_datetime, na.rm = TRUE),
    frequency = n(),
    monetary = sum(order_value, na.rm = TRUE),
    .groups = "drop"
  )

# Розрахунок recency (різниця в днях між max_date і останнім замовленням користувача)
rfm_values <- rfm_values %>%
  mutate(
    recency = round(as.numeric(difftime(max_date, last_order, units = "days")), 2)
  ) %>%
  select(user_id, recency, frequency, monetary)

# Об'єднуємо RFM-показники назад в основний датасет
data <- data %>%
  select(-any_of(c("recency", "frequency", "monetary"))) %>%
  left_join(rfm_values, by = "user_id")

# Перевіряємо результат
head(data)
summary(data$recency)

# Присвоєння RFM-оцінок (від 1 до 4 за квартилями)

data <- data %>%
  mutate(
    r_score = ntile(-recency, 4),
    f_score = ntile(frequency, 4),
    m_score = ntile(monetary, 4),
    rfm_score = r_score * 100 + f_score * 10 + m_score,
    rfm_total = r_score + f_score + m_score
  )

# Проводимо сегментацію клієнтів за сумою оцінок

data <- data %>%
  mutate(
    segment = case_when(
      rfm_total == 12 ~ "Чемпіони",
      rfm_total >= 9 & rfm_total <= 11 ~ "Лояльні користувачі",
      rfm_total >= 6 & rfm_total <= 8 ~ "Потенційні лоялісти",
      rfm_total >= 4 & rfm_total <= 5 ~ "В зоні ризику",
      rfm_total == 3 ~ "Втрачені"
    )
  )

head(data)

data

# Розрахунок коефіцієнтів еластичності кожного клієнта
user_elasticity_segment <- data %>%
  group_by(user_id, segment) %>%
  summarise(
    total_revenue = sum(order_value, na.rm = TRUE),
    avg_order_value = mean(order_value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    elasticity = log(total_revenue) / log(avg_order_value / total_revenue)
  )

# Прибрати клієнтів, які мають нескінченне значення коефіцієнту еластичності
user_elasticity_segment_clean <- user_elasticity_segment %>%
  filter(is.finite(elasticity))

# Переглянути результати
View(user_elasticity_segment_clean)

# Розрахунок середнього коефіцієнта еластичності по кожному сегменту
segment_elasticity <- user_elasticity_segment_clean %>%
  group_by(segment) %>%
  summarise(
    avg_elasticity = mean(elasticity, na.rm = TRUE),
    n_users = n(),
    .groups = "drop"
  )

segment_elasticity

# Побудова графіків для розвідувального аналізу даних (EDA)

# Кількість клієнтів по сегментах

ggplot(
  data %>% distinct(user_id, .keep_all = TRUE),
  aes(x = reorder(segment, segment, function(x) -length(x)))
) +
  geom_bar(fill = "steelblue") +
  geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.3, size = 4) +
  labs(
    title = "Розподіл кількості клієнтів за сегментами",
    x = "Сегмент",
    y = "Кількість клієнтів"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Кількість покупок клієнтів по сегментах

ggplot(data, aes(x = reorder(segment, segment, function(x) -length(x)))) +
  geom_bar(fill = "steelblue") +
  geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.3, size = 4) +
  labs(title = "Розподіл кількості покупок клієнтів за сегментами", x = "Сегмент", y = "Кількість покупок клієнтів") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Розподіл кількості клієнтів за кожним RFM-показником

ggplot(
  data %>% distinct(user_id, .keep_all = TRUE), 
  aes(x = recency)
) +
  geom_histogram(fill = "darkgreen", bins = 30, alpha = 0.8) +
  labs(
    title = "Розподіл показників давності (recency) серед клієнтів",
    x = "Давність (днів)",
    y = "Кількість клієнтів"
  ) +
  scale_y_continuous(breaks = 1:16) +
  scale_x_continuous(breaks = seq(0, max(data$recency), by = 10)) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

ggplot(
  data %>% distinct(user_id, .keep_all = TRUE), 
  aes(x = factor(frequency))
) +
  geom_bar(fill = "orange", alpha = 0.8) +
  labs(
    title = "Розподіл показників частоти (frequency) серед клієнтів",
    x = "Частота (кількість покупок)",
    y = "Кількість клієнтів"
  ) +
  scale_y_continuous(breaks = seq(0, max(data$monetary), by = 2)) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

ggplot(
  data %>% distinct(user_id, .keep_all = TRUE), 
  aes(x = monetary)
) +
  geom_histogram(fill = "purple", bins = 30, alpha = 0.8) +
  labs(
    title = "Розподіл показників грошової цінності (monetary) серед клієнтів",
    x = "Грошова цінність (загальна сума покупок)",
    y = "Кількість клієнтів"
  ) +
  scale_y_continuous(breaks = 1:13) +
  scale_x_continuous(breaks = seq(0, max(data$monetary), by = 100)) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Сумарний дохід по клієнтських сегментах

ggplot(
  data %>%
    group_by(segment) %>%
    summarise(total_revenue = sum(order_value), .groups = "drop") %>%
    arrange(desc(total_revenue)) %>%
    mutate(segment = factor(segment, levels = segment)),
  aes(x = segment, y = total_revenue)
) +
  geom_col(fill = "darkorange", alpha = 0.8) +
  geom_text(aes(label = round(total_revenue, 0)), vjust = -0.3, size = 4) +
  labs(
    title = "Розподілу загального доходу по клієнтських сегментах",
    x = "Сегмент",
    y = "Загальний дохід"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Середній чек по клієнтських сегментах

ggplot(
  data %>%
    group_by(segment) %>%
    summarise(avg_check = mean(order_value), .groups = "drop") %>%
    arrange(desc(avg_check)) %>%
    mutate(segment = factor(segment, levels = segment)),
  aes(x = segment, y = avg_check)
) +
  geom_col(fill = "seagreen") +
  geom_text(aes(label = round(avg_check, 1)), vjust = -0.3, size = 4) +
  labs(
    title = "Розподіл середнього чеку по клієнтських сегментах",
    x = "Сегмент",
    y = "Середній чек"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Середній обсяг витрат на одного клієнта (Monetary)

ggplot(
  data %>%
    distinct(user_id, .keep_all = TRUE) %>%
    group_by(segment) %>%
    summarise(avg_monetary_per_user = mean(monetary), .groups = "drop") %>%
    arrange(desc(avg_monetary_per_user)) %>%
    mutate(segment = factor(segment, levels = segment)),
  aes(x = segment, y = avg_monetary_per_user)
) +
  geom_col(fill = "seagreen") +
  geom_text(aes(label = round(avg_monetary_per_user, 1)), vjust = -0.3, size = 4) +
  labs(
    title = "Розподіл середньої суми витрат (monetary) на одного клієнта",
    x = "Сегмент",
    y = "Середня сума витрат клієнта"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# KNN (k nearest neighbours - k найближчих сусідів)

# Створюємо окремий датасет irfmc: user_id, r_score, f_score, m_score, class (оцінка від 1 до 5)

irfmc <- data %>%
  select(user_id, r_score, f_score, m_score, rfm_total) %>%
  mutate(
    class = case_when(
      rfm_total == 3 ~ 1,
      rfm_total >= 4 & rfm_total <= 5 ~ 2,
      rfm_total >= 6 & rfm_total <= 8 ~ 3,
      rfm_total >= 9 & rfm_total <= 11 ~ 4,
      rfm_total == 12 ~ 5
    )
  ) %>%
  select(user_id, r_score, f_score, m_score, class)

head(irfmc)
str(irfmc)
summary(irfmc)
tail(irfmc)

# Створюємо навчальну та тестову вибірку 

set.seed(101)

sample <- sample.split(irfmc$class, SplitRatio = .70)
train <- subset(irfmc, sample == TRUE)
test <- subset(irfmc, sample == FALSE)

# Будуємо модель KNN

predicted.class <- knn(train[2:4],test[2:4],train$class,k=2)

predicted.class

# Перевіряємо відсоток помилок

mean(test$class != predicted.class)

table(test$class, predicted.class)

# Створимо графік коефіцієнта помилок (неправильної класифікації)
# для значень k у діапазоні від 1 до 100.

predicted.class <- NULL
error.rate <- NULL

for(i in 1:100){
  set.seed(101)
  predicted.class <- knn(train[2:4],test[2:4],train$class,k=i)
  error.rate[i] <- mean(test$class != predicted.class)
}

k.values <- 1:100
error.df <- data.frame(error.rate,k.values)

ggplot(error.df,aes(x=k.values,y=error.rate)) +
  geom_point() +
  geom_line(lty="dotted",color='red') + 
  labs(
    x = "Значення k",
    y = "Коефіцієнт помилок класифікації"
  )

# Зчитуємо дані
dataa <- read.csv("RFMcsv.csv", sep = ";")

dataa$order_datetime <- as.POSIXct(dataa$order_datetime, format = "%d.%m.%Y %H:%M")

# Формуємо cohort1 — користувачі, які купували у січні
january_orders <- dataa %>%
  filter(year(order_datetime) == 2023 & month(order_datetime) == 1)

cohort1 <- unique(january_orders$user_id)

# Порожній список для узагальненої таблиці сегментів
segment_tracking <- list()

# Підготуємо імена змінних для збереження окремих таблиць по місяцях
month_names <- c("jan", "feb", "mar", "apr", "may", "jun",
                 "jul", "aug", "sep", "oct", "nov", "dec")

# Проходимо по всіх місяцях (1–12)
for (m in 1:12) {
  
  # Фільтруємо потрібний місяць та тільки користувачів з cohort1
  monthly_data <- dataa %>%
    filter(year(order_datetime) == 2023,
           month(order_datetime) == m,
           user_id %in% cohort1)
  if (nrow(monthly_data) == 0) {
    segment_df <- data.frame(user_id = cohort1, segment = NA)
    
    # Окремо створюємо порожню повну таблицю з NA
    full_month_df <- data.frame(
      user_id = cohort1,
      last_order = NA,
      frequency = NA,
      monetary = NA,
      recency = NA,
      r_score = NA,
      f_score = NA,
      m_score = NA,
      rfm_total = NA,
      segment = NA
    )
  } else {
    max_date <- max(monthly_data$order_datetime, na.rm = TRUE)
    
    rfm_values <- monthly_data %>%
      group_by(user_id) %>%
      summarise(
        last_order = max(order_datetime, na.rm = TRUE),
        frequency = n(),
        monetary = sum(order_value, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        recency = round(as.numeric(difftime(max_date, last_order, units = "days")), 2)
      )
    
    rfm_scored <- rfm_values %>%
      mutate(
        r_score = ntile(-recency, 4),
        f_score = ntile(frequency, 4),
        m_score = ntile(monetary, 4),
        rfm_total = r_score + f_score + m_score,
        segment = case_when(
          rfm_total == 12 ~ "Чемпіони",
          rfm_total >= 9 & rfm_total <= 11 ~ "Лояльні користувачі",
          rfm_total >= 6 & rfm_total <= 8 ~ "Потенційні лоялісти",
          rfm_total >= 4 & rfm_total <= 5 ~ "В зоні ризику",
          rfm_total == 3 ~ "Втрачені"
        )
      )
    
    # Універсальна таблиця тільки з user_id + segment
    segment_df <- data.frame(user_id = cohort1) %>%
      left_join(rfm_scored %>% select(user_id, segment), by = "user_id")
    
    # Повна таблиця на місяць
    full_month_df <- data.frame(user_id = cohort1) %>%
      left_join(rfm_scored, by = "user_id")
  }
  
  # Зберігаємо у список для об’єднання в rfm_matrix
  month_label <- month(m, label = TRUE, locale = "uk_UA.UTF-8")
  colnames(segment_df)[2] <- as.character(month_label)
  segment_tracking[[as.character(month_label)]] <- segment_df
  
  # Зберігаємо окрему повну таблицю за місяцями
  assign(paste0("rfm_", month_names[m]), full_month_df)
}

# Формуємо загальну матрицю змін сегментів
rfm_matrix <- Reduce(function(x, y) full_join(x, y, by = "user_id"), segment_tracking)

# Перевірка загальної матриці зміни сегментів по когорті 1
View(rfm_matrix)

# Графіки по когорті 1

# Як змінювалась кількість покупців з першої когорти щомісяця

ggplot(
  data.frame(
    month = month_names,
    active_users = sapply(month_names, function(m) {
      sum(!is.na(get(paste0("rfm_", m))$last_order))
    })
  ),
  aes(x = factor(month, levels = month_names), y = active_users)
) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = active_users), vjust = -0.3, size = 4) +
  labs(
    title = "Кількість активних користувачів з першої когорти по місяцях",
    x = "Місяць",
    y = "Кількість активних користувачів"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Як змінювалась кількість покупців по сегментах з першої когорти щомісяця

ggplot(
  do.call(rbind, lapply(month_names, function(m) {
    df <- get(paste0("rfm_", m))
    df$month <- m
    df %>%
      filter(!is.na(segment)) %>%
      group_by(segment) %>%
      summarise(count = sum(!is.na(last_order)), .groups = "drop") %>%
      mutate(month = m)
  })) %>%
    mutate(segment = factor(segment, levels = c(
      "Чемпіони", "Лояльні користувачі", "Потенційні лоялісти", "В зоні ризику", "Втрачені"
    ))),
  aes(x = factor(month, levels = month_names), y = count, fill = segment)
) +
  geom_col(position = "stack") +
  geom_text(aes(label = count), position = position_stack(vjust = 0.5), size = 3, color = "white") +
  scale_fill_manual(values = c(
    "Чемпіони" = "#e76bf3",
    "Лояльні користувачі" = "#00bf7d",
    "Потенційні лоялісти" = "#00b0f6",
    "В зоні ризику" = "#f8766d",
    "Втрачені" = "black"
  )) +
  labs(
    title = "Кількість активних користувачів по сегментах з першої когорти по місяцях",
    x = "Місяць",
    y = "Кількість активних користувачів",
    fill = "Сегмент"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Як змінювалась частка (у %) користувачів за сегментами з першої когорти по місяцях

ggplot(
  do.call(rbind, lapply(month_names, function(m) {
    df <- get(paste0("rfm_", m))
    df$month <- m
    df %>%
      filter(!is.na(segment)) %>%
      group_by(segment) %>%
      summarise(count = sum(!is.na(last_order)), .groups = "drop") %>%
      mutate(month = m)
  })) %>%
    group_by(month) %>%
    mutate(share = count / sum(count)) %>%
    ungroup() %>%
    mutate(segment = factor(segment, levels = c(
      "Чемпіони", "Лояльні користувачі", "Потенційні лоялісти", "В зоні ризику", "Втрачені"
    ))),
  aes(x = factor(month, levels = month_names), y = share, fill = segment)
) +
  geom_col(position = "stack") +
  geom_text(aes(label = percent(share, accuracy = 1)), 
            position = position_stack(vjust = 0.5), size = 3, color = "white") +
  scale_fill_manual(values = c(
    "Чемпіони" = "#e76bf3",
    "Лояльні користувачі" = "#00bf7d",
    "Потенційні лоялісти" = "#00b0f6",
    "В зоні ризику" = "#f8766d",
    "Втрачені" = "black"
  )) +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "Частка активних користувачів за сегментами з першої когорти по місяцях",
    x = "Місяць",
    y = "Частка від усіх активних користувачів",
    fill = "Сегмент"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Формуємо cohort2 — користувачі, які купували у лютому
february_orders <- dataa %>%
  filter(year(order_datetime) == 2023 & month(order_datetime) == 2)

cohort2 <- unique(february_orders$user_id)

# Проходимо по місяцях (з 2 по 12, тобто з лютого по грудень)
for (m in 2:12) {
  
  # Фільтруємо потрібний місяць та тільки користувачів з cohort2
  monthly_data <- dataa %>%
    filter(year(order_datetime) == 2023,
           month(order_datetime) == m,
           user_id %in% cohort2)
  
  if (nrow(monthly_data) == 0) {
    # Якщо у місяці немає покупок від цієї когорти - всі NA
    full_month_df <- data.frame(
      user_id = cohort2,
      last_order = NA, frequency = NA, monetary = NA, recency = NA,
      r_score = NA, f_score = NA, m_score = NA, rfm_total = NA, segment = NA
    )
  } else {
    max_date <- max(monthly_data$order_datetime, na.rm = TRUE)
    
    rfm_values <- monthly_data %>%
      group_by(user_id) %>%
      summarise(
        last_order = max(order_datetime, na.rm = TRUE),
        frequency = n(),
        monetary = sum(order_value, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        recency = round(as.numeric(difftime(max_date, last_order, units = "days")), 2)
      )
    
    rfm_scored <- rfm_values %>%
      mutate(
        r_score = ntile(-recency, 4),
        f_score = ntile(frequency, 4),
        m_score = ntile(monetary, 4),
        rfm_total = r_score + f_score + m_score,
        segment = case_when(
          rfm_total == 12 ~ "Чемпіони",
          rfm_total >= 9 & rfm_total <= 11 ~ "Лояльні користувачі",
          rfm_total >= 6 & rfm_total <= 8 ~ "Потенційні лоялісти",
          rfm_total >= 4 & rfm_total <= 5 ~ "В зоні ризику",
          rfm_total == 3 ~ "Втрачені"
        )
      )
    
    full_month_df <- data.frame(user_id = cohort2) %>%
      left_join(rfm_scored, by = "user_id")
  }
  
  assign(paste0("rfm_c2_", month_names[m]), full_month_df)
}

# Графіки по когорті 2

# Як змінювалась кількість покупців по сегментах з другої когорти щомісяця

ggplot(
  do.call(rbind, lapply(2:12, function(m) {
    df <- get(paste0("rfm_c2_", month_names[m]))
    df$month <- month_names[m]
    
    df %>%
      filter(!is.na(segment)) %>%
      group_by(segment) %>%
      summarise(count = sum(!is.na(last_order)), .groups = "drop") %>%
      mutate(month = month_names[m])
  })) %>%
    mutate(
      segment = factor(segment, levels = c(
        "Чемпіони", "Лояльні користувачі", "Потенційні лоялісти", "В зоні ризику", "Втрачені"
      )),
      month = factor(month, levels = month_names[2:12])
    ),
  aes(x = month, y = count, fill = segment)
) +
  geom_col(position = "stack") +
  geom_text(aes(label = count), position = position_stack(vjust = 0.5), size = 3, color = "white") +
  scale_fill_manual(values = c(
    "Чемпіони" = "#e76bf3",
    "Лояльні користувачі" = "#00bf7d",
    "Потенційні лоялісти" = "#00b0f6",
    "В зоні ризику" = "#f8766d",
    "Втрачені" = "black"
  )) +
  labs(
    title = "Кількість активних користувачів по сегментах з другої когорти по місяцях",
    x = "Місяць",
    y = "Кількість активних користувачів",
    fill = "Сегмент"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Як змінювалась частка (у %) користувачів за сегментами з другої когорти по місяцях

ggplot(
  do.call(rbind, lapply(2:12, function(m) {
    df <- get(paste0("rfm_c2_", month_names[m]))
    df$month <- month_names[m]
    
    df %>%
      filter(!is.na(segment)) %>%
      group_by(segment) %>%
      summarise(count = sum(!is.na(last_order)), .groups = "drop") %>%
      mutate(month = month_names[m])
  })) %>%
    group_by(month) %>%
    mutate(share = count / sum(count)) %>%
    ungroup() %>%
    mutate(
      segment = factor(segment, levels = c(
        "Чемпіони", "Лояльні користувачі", "Потенційні лоялісти", "В зоні ризику", "Втрачені"
      )),
      month = factor(month, levels = month_names[2:12]) 
    ),
  aes(x = month, y = share, fill = segment)
) +
  geom_col(position = "stack") +
  geom_text(aes(label = percent(share, accuracy = 1)), 
            position = position_stack(vjust = 0.5), size = 3, color = "white") +
  scale_fill_manual(values = c(
    "Чемпіони" = "#e76bf3",
    "Лояльні користувачі" = "#00bf7d",
    "Потенційні лоялісти" = "#00b0f6",
    "В зоні ризику" = "#f8766d",
    "Втрачені" = "black"
  )) +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "Частка активних користувачів за сегментами з другої когорти по місяцях",
    x = "Місяць",
    y = "Частка від усіх активних користувачів",
    fill = "Сегмент"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Формуємо cohort3 — користувачі, які купували у березні
march_orders <- dataa %>%
  filter(year(order_datetime) == 2023 & month(order_datetime) == 3)

cohort3 <- unique(march_orders$user_id)

# Проходимо по місяцях (з 3 по 12, тобто з березня по грудень)
for (m in 3:12) {
  
  monthly_data <- dataa %>%
    filter(year(order_datetime) == 2023,
           month(order_datetime) == m,
           user_id %in% cohort3)
  
  if (nrow(monthly_data) == 0) {
    full_month_df <- data.frame(
      user_id = cohort3,
      last_order = NA, frequency = NA, monetary = NA, recency = NA,
      r_score = NA, f_score = NA, m_score = NA, rfm_total = NA, segment = NA
    )
  } else {
    max_date <- max(monthly_data$order_datetime, na.rm = TRUE)
    
    rfm_values <- monthly_data %>%
      group_by(user_id) %>%
      summarise(
        last_order = max(order_datetime, na.rm = TRUE),
        frequency = n(),
        monetary = sum(order_value, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        recency = round(as.numeric(difftime(max_date, last_order, units = "days")), 2)
      )
    
    rfm_scored <- rfm_values %>%
      mutate(
        r_score = ntile(-recency, 4),
        f_score = ntile(frequency, 4),
        m_score = ntile(monetary, 4),
        rfm_total = r_score + f_score + m_score,
        segment = case_when(
          rfm_total == 12 ~ "Чемпіони",
          rfm_total >= 9 & rfm_total <= 11 ~ "Лояльні користувачі",
          rfm_total >= 6 & rfm_total <= 8 ~ "Потенційні лоялісти",
          rfm_total >= 4 & rfm_total <= 5 ~ "В зоні ризику",
          rfm_total == 3 ~ "Втрачені"
        )
      )
    
    full_month_df <- data.frame(user_id = cohort3) %>%
      left_join(rfm_scored, by = "user_id")
  }
  assign(paste0("rfm_c3_", month_names[m]), full_month_df)
}

# Графіки по когорті 3

# Як змінювалась кількість покупців по сегментах з третьої когорти щомісяця

ggplot(
  do.call(rbind, lapply(3:12, function(m) {
    df <- get(paste0("rfm_c3_", month_names[m]))
    df$month <- month_names[m]
    
    df %>%
      filter(!is.na(segment)) %>%
      group_by(segment) %>%
      summarise(count = sum(!is.na(last_order)), .groups = "drop") %>%
      mutate(month = month_names[m])
  })) %>%
    mutate(
      segment = factor(segment, levels = c(
        "Чемпіони", "Лояльні користувачі", "Потенційні лоялісти", "В зоні ризику", "Втрачені"
      )),
      month = factor(month, levels = month_names[3:12])
    ),
  aes(x = month, y = count, fill = segment)
) +
  geom_col(position = "stack") +
  geom_text(aes(label = count), position = position_stack(vjust = 0.5), size = 3, color = "white") +
  scale_fill_manual(values = c(
    "Чемпіони" = "#e76bf3",
    "Лояльні користувачі" = "#00bf7d",
    "Потенційні лоялісти" = "#00b0f6",
    "В зоні ризику" = "#f8766d",
    "Втрачені" = "black"
  )) +
  labs(
    title = "Кількість активних користувачів по сегментах з третьої когорти по місяцях",
    x = "Місяць",
    y = "Кількість активних користувачів",
    fill = "Сегмент"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Як змінювалась частка (у %) користувачів за сегментами з третьої когорти по місяцях

ggplot(
  do.call(rbind, lapply(3:12, function(m) {
    df <- get(paste0("rfm_c3_", month_names[m]))
    df$month <- month_names[m]
    
    df %>%
      filter(!is.na(segment)) %>%
      group_by(segment) %>%
      summarise(count = sum(!is.na(last_order)), .groups = "drop") %>%
      mutate(month = month_names[m])
  })) %>%
    group_by(month) %>%
    mutate(share = count / sum(count)) %>%
    ungroup() %>%
    mutate(
      segment = factor(segment, levels = c(
        "Чемпіони", "Лояльні користувачі", "Потенційні лоялісти", "В зоні ризику", "Втрачені"
      )),
      month = factor(month, levels = month_names[3:12]) 
    ),
  aes(x = month, y = share, fill = segment)
) +
  geom_col(position = "stack") +
  geom_text(aes(label = percent(share, accuracy = 1)), 
            position = position_stack(vjust = 0.5), size = 3, color = "white") +
  scale_fill_manual(values = c(
    "Чемпіони" = "#e76bf3",
    "Лояльні користувачі" = "#00bf7d",
    "Потенційні лоялісти" = "#00b0f6",
    "В зоні ризику" = "#f8766d",
    "Втрачені" = "black"
  )) +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "Частка активних користувачів за сегментами з третьої когорти по місяцях",
    x = "Місяць",
    y = "Частка від усіх активних користувачів",
    fill = "Сегмент"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Розрахунок цінової еластичності попиту
user_elasticity <- dataa %>%
  filter(user_id %in% cohort1) %>%
  group_by(user_id) %>%
  summarise(
    total_revenue = sum(order_value, na.rm = TRUE),
    avg_order_value = mean(order_value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    elasticity = log(total_revenue) / log(avg_order_value / total_revenue)
  ) %>%
  select(user_id, elasticity)

# Визначення моди сегмента для кожного клієнта
segment_mode_df <- rfm_matrix %>%
  pivot_longer(-user_id, names_to = "month", values_to = "segment") %>%
  filter(!is.na(segment)) %>%
  group_by(user_id, segment) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(user_id) %>%
  filter(n == max(n)) %>%
  slice_min(order_by = match(segment, c("Чемпіони", "Лояльні користувачі", "Потенційні лоялісти", "В зоні ризику", "Втрачені")), n = 1) %>%
  ungroup() %>%
  select(user_id, segment_mode = segment)

# Визначення кількості місяців у яких клієнти робили покупки
user_months <- rfm_matrix %>%
  pivot_longer(-user_id, names_to = "month", values_to = "segment") %>%
  group_by(user_id) %>%
  summarise(months_active = sum(!is.na(segment)), .groups = "drop")

# Об'єднуємо дані
final_df <- as.data.frame(cohort1) %>%
  rename(user_id = cohort1) %>%
  left_join(user_elasticity, by = "user_id") %>%
  left_join(segment_mode_df, by = "user_id") %>%
  left_join(user_months, by = "user_id")

# Вибір клієнтів з когорти 1 яким буде надано знижку за відповідними критеріями
discounted_users <- final_df %>%
  filter(
    months_active >= 6,
    segment_mode %in% c("В зоні ризику", "Потенційні лоялісти"),
    elasticity <= -1
  )

# Статистика по транзакціях клієнтів, яким буде надана знижка
user_stats <- dataa %>%
  filter(user_id %in% discounted_users$user_id) %>%
  group_by(user_id) %>%
  summarise(
    transactions = n(),
    avg_order_value = mean(order_value),
    total_revenue = sum(order_value),
    .groups = "drop"
  )

# Об'єднання всіх характеристик клієнтів, яким буде надана знижка
discounted_final_df <- discounted_users %>%
  inner_join(user_stats, by = "user_id") %>%
  mutate(
    discount = case_when(
      segment_mode == "В зоні ризику" ~ -0.3,
      segment_mode == "Потенційні лоялісти" ~ -0.2
    ),
    percent_demand_change = discount * elasticity,
    change_average_check_amount = (1 + discount) * (1 + percent_demand_change),
    percent_price_change = change_average_check_amount - 1,
    new_transactions = transactions * (1 + percent_demand_change),
    new_avg_check = percent_price_change * avg_order_value + avg_order_value,
    new_revenue = new_transactions * new_avg_check
  )

# Розрахунок оновленої та фактичної виручки для когорти 1
adjusted_revenue <- sum(discounted_final_df$new_revenue, na.rm = TRUE) +
  sum(dataa %>% filter(user_id %in% cohort1 & !(user_id %in% discounted_final_df$user_id)) %>% pull(order_value), na.rm = TRUE)

original_revenue <- sum(dataa %>% filter(user_id %in% cohort1) %>% pull(order_value), na.rm = TRUE)

# Зміна виручки в абсолютному та відносному вираженні
delta_revenue <- adjusted_revenue - original_revenue
delta_percent <- 100 * delta_revenue / original_revenue


cat("Фактична виручка:", round(original_revenue, 2))
cat("Оновлена виручка (з урахуванням знижок):", round(adjusted_revenue, 2))
cat("Зміна виручки:", round(delta_revenue, 2))
cat("Зміна виручки у відсотках:", round(delta_percent, 2), "%\n")

# Побудова графіку для порівняння фактичної та оновленої виручки

ggplot(
  data = data.frame(
    Категорія = factor(
      c("Фактична виручка", "Оновлена виручка"),
      levels = c("Фактична виручка", "Оновлена виручка")
    ),
    Значення = c(original_revenue, adjusted_revenue)
  ),
  aes(x = Категорія, y = Значення, fill = Категорія)
) +
  geom_bar(stat = "identity", width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = round(Значення, 2)), vjust = -0.5, size = 5) +
  scale_fill_manual(values = c("Фактична виручка" = "#f8766d", "Оновлена виручка" = "#00bfc4")) +
  labs(
    title = "Зміна виручки після застосування знижок",
    y = "Виручка", x = ""
  ) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(hjust = 0.5))
