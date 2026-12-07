# =====================================================================
#  Εβδομάδα 10 · Οπτικοποίηση δεδομένων με ggplot2
#  Βάσεις Δεδομένων και Επιχειρηματική Αναλυτική · Πανεπιστήμιο Πειραιώς
#  Δεδομένα: τα CSV του UniStyle (φάκελος UniStyle_CSV, εβδ. 6β)
#  Δεν χρειάζεται βάση δεδομένων — δουλεύει παντού (και σε Mac).
# =====================================================================

# install.packages(c("dplyr", "ggplot2"))   # μία φορά (βγάλτε το # αν χρειαστεί)
library(dplyr)
library(ggplot2)

# ---- 0. Φάκελος & δεδομένα ------------------------------------------
# Session → Set Working Directory → Choose Directory… → ο φάκελος UniStyle_CSV
# ή: setwd("C:/Users/.../UniStyle_CSV")
getwd()

orders   <- read.csv("Orders.csv")
items    <- read.csv("OrderItems.csv")
products <- read.csv("Products.csv")
daily    <- read.csv("UniStyle_Daily.csv")

# ---- 1. Ένας πίνακας για όλα τα γραφήματα (τα JOIN της SQL) --------
sales <- items |>
  inner_join(orders,   by = "OrderID") |>
  filter(Status == "Delivered") |>
  inner_join(products, by = "ProductID") |>
  mutate(NetSales  = round(Quantity * UnitPrice * (1 - DiscountPct), 2),
         OrderDate = as.Date(OrderDate),
         Year      = as.numeric(format(OrderDate, "%Y")),
         Month     = as.numeric(format(OrderDate, "%m")))

nrow(sales)                                              # 4806
sales |> group_by(Year) |> summarise(Sales = sum(NetSales))
# Έλεγχος: 2024 = 153.305,92 € · 2025 = 172.812,33 € (ίδια με SQL και Excel)

# ---- 2. Ράβδοι: πωλήσεις 2025 ανά κατηγορία ---------------------------
cat25 <- sales |>
  filter(Year == 2025) |>
  group_by(Category) |>
  summarise(Sales = sum(NetSales))
cat25

ggplot(cat25, aes(x = reorder(Category, Sales), y = Sales / 1000)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Τα μπουφάν φέρνουν το 1/4 των πωλήσεων του 2025",
       x = NULL, y = "Καθαρές πωλήσεις (χιλ. €)")

# ---- 3. Γραμμή: πωλήσεις ανά μήνα, 2024 vs 2025 ----------------------
monthly <- sales |>
  group_by(Year, Month) |>
  summarise(Sales = sum(NetSales), .groups = "drop")

ggplot(monthly, aes(x = Month, y = Sales, colour = factor(Year))) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = 1:12) +
  labs(title = "Νοέμβριος–Δεκέμβριος: σχεδόν το 1/3 της χρονιάς",
       x = "Μήνας", y = "Πωλήσεις (€)", colour = "Έτος")

# ---- 4. Διασπορά + γραμμή παλινδρόμησης (εβδ. 6) ----------------------
ggplot(daily, aes(x = AdSpend, y = Revenue)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm") +
  labs(title = "Κάθε 1 € διαφήμισης ≈ 4 € πωλήσεις",
       x = "AdSpend (€/ημέρα)", y = "Revenue (€/ημέρα)")

coef(lm(Revenue ~ AdSpend, data = daily))     # 50,46 και 4,08 — η μπλε γραμμή

# ---- 5. Κατανομές: ιστόγραμμα & boxplot ------------------------------
ggplot(daily, aes(x = Revenue)) +
  geom_histogram(binwidth = 100) +
  labs(title = "Λίγες πολύ καλές ημέρες «τραβούν» τον μέσο", x = "€/ημέρα", y = "ημέρες")

mean(daily$Revenue); median(daily$Revenue)    # 446 > 349: ασύμμετρη κατανομή

ggplot(daily, aes(x = factor(Weekend), y = Revenue)) +
  geom_boxplot() +
  labs(x = "Weekend (0 = καθημερινή, 1 = Σαββατοκύριακο)", y = "€/ημέρα")

# ---- 6. Πολλά μικρά γραφήματα & αποθήκευση ---------------------------
ch <- sales |>
  group_by(Year, Month, Channel) |>
  summarise(Sales = sum(NetSales), .groups = "drop")

p <- ggplot(ch, aes(x = Month, y = Sales, colour = Channel)) +
  geom_line() +
  facet_wrap(~ Year) +
  scale_x_continuous(breaks = 1:12) +
  labs(title = "Το App κερδίζει έδαφος το 2025", y = "Πωλήσεις (€)")
p

ggsave("app_web.png", plot = p, width = 8, height = 4)   # στον φάκελο του getwd()


# =====================================================================
#  ΑΣΚΗΣΗ 2 (40 λεπτά)
# =====================================================================

# (β) Ποσοστό επιστροφών ανά κατηγορία (2024–2025), ταξινομημένες ράβδοι.
#     Βοήθεια: summarise(ReturnPct = mean(Returned) * 100)
#     Έλεγχος: Jeans 17,4% · Accessories 3,1%


# (γ) Το «κακό» γράφημα: τρέξτε το και μετά κάντε το ταξινομημένες ράβδους
#     με τίτλο-συμπέρασμα (δείτε την ενότητα 2).
ggplot(cat25, aes(x = "", y = Sales, fill = Category)) +
  geom_col() +
  coord_polar(theta = "y") +
  labs(title = "Πωλήσεις ανά κατηγορία")


# (δ) Μερίδιο App/Web ανά έτος: ράβδοι στο 100%.
#     Βοήθεια: aes(x = factor(Year), y = Sales, fill = Channel) + geom_col(position = "fill")
#     Έλεγχος: App 2024 = 27,5% · App 2025 = 40,1%


# (ε) ggsave() το καλύτερο γράφημά σας ως .png


# ΠΡΟΚΛΗΣΗ: πωλήσεις 2025 ανά περιφέρεια (Region).
#   Χρειάζεται Customers.csv και Cities.csv — και καθάρισμα των πόλεων:
#   customers$City <- tools::toTitleCase(tolower(trimws(customers$City)))
#   customers$City[customers$City == "Athina"] <- "Athens"
#   Έλεγχος: Attica 2025 = 75.961,62 €
