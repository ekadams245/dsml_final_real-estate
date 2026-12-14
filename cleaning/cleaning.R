# cleaning.R
# Combine the four quarters of raw Taipei home sales and clean them
# into ONE clean file: cleaning/taipei_homes_clean.csv
# Raw data: 實價登錄 (What I hope means actual sale prices), Ministry of the Interior,
#   https://plvr.land.moi.gov.tw  -> Taipei purchase contracts
#   (a_lvr_land_a.csv), Q4 2025 to Q3 2026. 

# Setting up notebooks 
library(tidyverse)

#Step 1. Import the my four quarters of data 
#Notes: The second row of each file repeats the column names in English,  so we remove it with slice(-1), and use cols(.default = "c") reads every column as text first;

Q4_2025 = read_csv("raw_data/114S4/a_lvr_land_a.csv", col_types = cols(.default = "c")) %>% slice(-1)
Q1_2026 = read_csv("raw_data/115S1/a_lvr_land_a.csv", col_types = cols(.default = "c")) %>% slice(-1)
Q2_2026 = read_csv("raw_data/115S2/a_lvr_land_a.csv", col_types = cols(.default = "c")) %>% slice(-1)
Q3_2026 = read_csv("raw_data/115S3/a_lvr_land_a.csv", col_types = cols(.default = "c")) %>% slice(-1)

#Add a column that says which quarter each sale is from
Q4_2025 = Q4_2025 %>% mutate(quarter = "Q4/2025")
Q1_2026 = Q1_2026 %>% mutate(quarter = "Q1/2026")
Q2_2026 = Q2_2026 %>% mutate(quarter = "Q2/2026")
Q3_2026 = Q3_2026 %>% mutate(quarter = "Q3/2026")

#Combine the four quarters into one dataframe
Raw = bind_rows(Q4_2025, Q1_2026, Q2_2026, Q3_2026)

nrow(Raw)   # 22,595 sales

#Step 2. Give the columns English names (for later practical use)

Homes = Raw %>%
  rename(
    district      = 鄉鎮市區,                  # district
    what_was_sold = 交易標的,                  # land + building (+ parking)
    units         = 交易筆棟數,                # number of land / building / parking units
    use           = 主要用途,                  # main use
    building_type = 建物型態,                  # building type
    floor         = 移轉層次,                  # which floor was sold
    floors_total  = 總樓層數,                  # floors in the building
    sale_date     = 交易年月日,                # date of sale, e.g. 1150902
    built_date    = 建築完成年月,              # date the building was finished
    area_m2       = 建物移轉總面積平方公尺,    # floor area incl. parking (m²)
    parking_area  = 車位移轉總面積平方公尺,    # parking area (m²)
    rooms         = `建物現況格局-房`,         # bedrooms
    baths         = `建物現況格局-衛`,         # bathrooms
    management    = 有無管理組織,              # building management: 有 = yes
    total_price   = 總價元,                    # total price paid (NT$)
    price_m2      = 單價元平方公尺,            # price per m² (NT$), parking taken out
    parking_price = 車位總價元,                # price of the parking space (NT$)
    notes         = 備註                       # notes, e.g. "sale between relatives"
  ) %>%
  select(quarter, district, what_was_sold, units, use, building_type,
         floor, floors_total, sale_date, built_date, area_m2, parking_area,
         rooms, baths, management, total_price, price_m2, parking_price, notes)


#Step 3. Keep only normal home sales 

Homes = Homes %>%
  mutate(
    parking_price = as.numeric(parking_price),
    notes         = replace_na(notes, "")      # empty note instead of NA
  ) %>%
  # an apartment with its land share (房地), not land only or parking only
  filter(str_detect(what_was_sold, "^房地")) %>%
  # used as a home
  filter(use == "住家用") %>%
  # the three common building types: high-rise, mid-rise, walk-up
  filter(building_type %in% c("住宅大樓(11層含以上有電梯)",
                              "華廈(10層含以下有電梯)",
                              "公寓(5樓含以下無電梯)")) %>%
  # exactly one home in the contract
  filter(str_detect(units, "建物1車位")) %>%
  # no special cases: sales to relatives, pre-sales, defects, government ...
  filter(!str_detect(notes, "特殊關係|親友|預售屋|分件登記|瑕疵|急買急賣|債權債務|政府機關|容積代金|公共設施保留地|毛胚")) %>%
  # if a parking space was sold, it must have its own price
  # (otherwise the price per m² is wrong)
  filter(!(str_detect(what_was_sold, "車位") & parking_price == 0))

nrow(Homes)   # 8,183 sales


#Step 4. Turn text into numbers for further analysis

# 4a. Floors are written in Chinese, e.g. "二十三層，陽臺" = 23rd floor, balcony.
#     Keep the part before "層", then swap Chinese digits for numbers.
#     "十" (ten) needs care: 十五 = 15, 二十 = 20, 二十三 = 23, 十 = 10.
chinese_digits = c("一" = "1", "二" = "2", "三" = "3", "四" = "4", "五" = "5",
                   "六" = "6", "七" = "7", "八" = "8", "九" = "9")

Homes = Homes %>%
  mutate(
    floor = str_remove(floor, "層.*"),                 # "二十三層，陽臺" -> "二十三"
    floor = str_replace_all(floor, chinese_digits),    # "二十三" -> "2十3"
    floor = str_replace(floor, "^十", "1十"),          # "十5" -> "1十5"
    floor = str_replace(floor, "十$", "十0"),          # "2十" -> "2十0"
    floor = str_remove(floor, "十"),                   # "2十3" -> "23"
    floor = suppressWarnings(as.numeric(floor)),       # basement only ("地下") -> NA
    
    floors_total = str_remove(floors_total, "層.*"),
    floors_total = str_replace_all(floors_total, chinese_digits),
    floors_total = str_replace(floors_total, "^十", "1十"),
    floors_total = str_replace(floors_total, "十$", "十0"),
    floors_total = str_remove(floors_total, "十"),
    floors_total = suppressWarnings(as.numeric(floors_total))
  )

# 4b. Dates use Taiwan's Minguo calendar: 1150902 = year 115, month 09, day 02.
#     Year 115 + 1911 = 2026. Age = sale date - date the building was finished.
Homes = Homes %>%
  mutate(
    sale_date   = as.numeric(sale_date),
    built_date  = suppressWarnings(as.numeric(built_date)),
    sale_year   = floor(sale_date / 10000) + 1911,
    sale_month  = floor(sale_date / 100) %% 100,
    built_year  = floor(built_date / 10000) + 1911,
    built_month = floor(built_date / 100) %% 100,
    # if the month is unknown (00), use the middle of the year
    sale_month  = if_else(sale_month >= 1 & sale_month <= 12, sale_month, 6.5),
    built_month = if_else(built_month >= 1 & built_month <= 12, built_month, 6.5),
    age         = (sale_year + sale_month / 12) - (built_year + built_month / 12)
  )

# 4c. The other numbers
Homes = Homes %>%
  mutate(
    total_price  = as.numeric(total_price),                         # NT$
    price_m2     = as.numeric(price_m2) / 1000,                     # thousand NT$ per m²
    parking_area = replace_na(as.numeric(parking_area), 0),
    area_m2      = as.numeric(area_m2) - parking_area,              # home only, no parking
    rooms        = as.numeric(rooms),
    baths        = as.numeric(baths),
    managed      = if_else(management == "有", 1, 0),               # 1 = has management
    parking      = if_else(str_detect(what_was_sold, "車位"), 1, 0) # 1 = sold with parking
  )

# Step 5. English names for districts and building types

Homes = Homes %>%
  mutate(
    district = case_when(
      district == "中正區" ~ "Zhongzheng",
      district == "大同區" ~ "Datong",
      district == "中山區" ~ "Zhongshan",
      district == "松山區" ~ "Songshan",
      district == "大安區" ~ "Da'an",
      district == "萬華區" ~ "Wanhua",
      district == "信義區" ~ "Xinyi",
      district == "士林區" ~ "Shilin",
      district == "北投區" ~ "Beitou",
      district == "內湖區" ~ "Neihu",
      district == "南港區" ~ "Nangang",
      district == "文山區" ~ "Wenshan"
    ),
    building_type = case_when(
      building_type == "住宅大樓(11層含以上有電梯)" ~ "High-rise",   # 11+ floors, elevator
      building_type == "華廈(10層含以下有電梯)"     ~ "Mid-rise",    # up to 10 floors, elevator
      building_type == "公寓(5樓含以下無電梯)"      ~ "Walk-up"      # up to 5 floors, no elevator
    )
  )


# Step 6. Keep the final columns and remove bad rows

Clean = Homes %>%
  select(quarter, district, building_type, total_price, price_m2, area_m2,
         age, floor, floors_total, rooms, baths, managed, parking) %>%
  drop_na() %>%                  # remove sales with a missing value
  filter(area_m2 >= 15) %>%      # no tiny units
  filter(age >= 0) %>%           # building finished before the sale
  filter(floor <= floors_total) %>%
  filter(price_m2 >= 50)         # at least NT$50,000 per m²

nrow(Clean)   # 8,066 sales
skimr::skim(Clean)


# Step 7. Save the one clean file 

write_csv(Clean, "cleaning/taipei_homes_clean.csv")

