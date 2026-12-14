# =====================================================================
#  Εβδομάδα 12 · Μηχανική μάθηση: ποια είδη επιστρέφονται;
#  Βάσεις Δεδομένων και Επιχειρηματική Αναλυτική · Πανεπιστήμιο Πειραιώς
#  Δεδομένα: τα CSV του UniStyle (φάκελος UniStyle_CSV) — δεν χρειάζεται βάση
# =====================================================================

# Το rpart έρχεται μαζί με την R. Τα άλλα δύο, μία φορά (βγάλτε το #):
# install.packages(c("dplyr", "rpart.plot"))
library(dplyr)
library(rpart)
library(rpart.plot)      # αν δεν εγκαθίσταται: δείτε την ενότητα 4

# ---- 0. Φάκελος -----------------------------------------------------
# Session → Set Working Directory → Choose Directory… → UniStyle_CSV
getwd()

# ---- 1. Δεδομένα: ένας πίνακας, μία γραμμή ανά είδος -----------------
items    <- read.csv("OrderItems.csv", na.strings = "")
orders   <- read.csv("Orders.csv")
products <- read.csv("Products.csv")

df <- items |>
  inner_join(orders,   by = "OrderID") |>
  filter(Status == "Delivered") |>
  inner_join(select(products, ProductID, Category, Gender), by = "ProductID") |>
  mutate(Year     = as.numeric(substr(OrderDate, 1, 4)),
         Returned = factor(ifelse(Returned == 1, "Yes", "No")),
         Category = factor(Category),
         Channel  = factor(Channel),
         Size     = factor(Size))

nrow(df)                          # 4806
table(df$Returned)                # No 4253 · Yes 553
prop.table(table(df$Returned))    # 0.885 · 0.115

# ---- 2. Εκπαίδευση (70%) και έλεγχος (30%) ---------------------------
test_rows <- df$OrderID %% 10 >= 7      # τελευταίο ψηφίο 7, 8 ή 9
train <- df[!test_rows, ]
test  <- df[ test_rows, ]
nrow(train); nrow(test)                 # 3384 · 1422

# Ποσοστό επιστροφών ανά κατηγορία (εκπαίδευση) — η «Άσκηση 1» στην R
train |>
  group_by(Category) |>
  summarise(Items = n(), ReturnPct = round(mean(Returned == "Yes") * 100, 1)) |>
  arrange(desc(ReturnPct))

# Το «μοντέλο» που λέει πάντα No
mean(test$Returned == "No")             # 0.893 — ακρίβεια 89,3%!

# ---- 3. Δέντρο με τις προεπιλογές ------------------------------------
m0 <- rpart(Returned ~ Category + Channel + DiscountPct + Year,
            data = train, method = "class")
m0                                      # μόνο «root»: πάντα No

# ---- 4. Δέντρο με πίνακα κόστους -------------------------------------
# Μια χαμένη επιστροφή κοστίζει 6 φορές όσο ένα περιττό μήνυμα
kostos <- matrix(c(0, 6, 1, 0), nrow = 2)   # γραμμές = πραγματικό (No, Yes)
kostos                                      # στήλες  = πρόβλεψη  (No, Yes)

m1 <- rpart(Returned ~ Category + Channel + DiscountPct + Year,
            data = train, method = "class",
            parms = list(loss = kostos))
m1                                      # 3 φύλλα

rpart.plot(m1, extra = 106)             # πιθανότητα «Yes» και % των ειδών
# Χωρίς rpart.plot:
# plot(m1, margin = 0.1); text(m1, use.n = TRUE)

# ---- 5. Αξιολόγηση στο test ------------------------------------------
pred <- predict(m1, test, type = "class")
cm <- table(Πραγματικό = test$Returned, Πρόβλεψη = pred)
cm                                      # 837 433 / 69 83

accuracy  <- sum(diag(cm)) / sum(cm)              # 0.647
precision <- cm["Yes", "Yes"] / sum(cm[, "Yes"])  # 0.161
recall    <- cm["Yes", "Yes"] / sum(cm["Yes", ])  # 0.546
round(c(accuracy = accuracy, precision = precision, recall = recall), 3)

# Μια βοηθητική συνάρτηση για τις ασκήσεις
metrics <- function(model, data) {
  p  <- predict(model, data, type = "class")
  cm <- table(data$Returned, p)
  c(accuracy  = sum(diag(cm)) / sum(cm),
    precision = cm[2, 2] / sum(cm[, 2]),
    recall    = cm[2, 2] / sum(cm[2, ]))
}
round(rbind(train = metrics(m1, train), test = metrics(m1, test)), 3)


# =====================================================================
#  ΑΣΚΗΣΗ 3 · Overfitting & νέες στήλες (20 λεπτά)
# =====================================================================
# (α) Φτιάξτε το m2: ίδιο με το m1, αλλά με cp = 0.001.
#     Πόσα φύλλα έχει;  sum(m2$frame$var == "<leaf>")


# (β) Συγκρίνετε m1 και m2 με τη metrics() σε train ΚΑΙ test.
#     Ποιο είναι καλύτερο στο train; Ποιο στο test;


# (γ) Προσθέστε το Size στον τύπο του m1. Αλλάζει το δέντρο;


# (δ) Συζήτηση: είναι το Size πραγματική αιτία ή σύμπτωση;


# =====================================================================
#  ΑΣΚΗΣΗ 4 · AI & διαρροή πληροφορίας (15 λεπτά)
# =====================================================================
# (α) print(m1) → επικολλήστε την έξοδο σε ένα AI και ζητήστε εξήγηση
#     για έναν διευθυντή. Ελέγξτε κάθε νούμερο.
# (β) Ρωτήστε το AI πώς να ανεβάσετε την ακρίβεια. Κρίνετε την απάντηση.
# (γ) Η διαρροή:
train$HasReason <- ifelse(is.na(train$ReturnReason), "No", "Yes")
test$HasReason  <- ifelse(is.na(test$ReturnReason),  "No", "Yes")
#     Φτιάξτε m3 <- rpart(Returned ~ Category + HasReason, ...) και
#     υπολογίστε metrics(m3, test). Γιατί δεν το χρησιμοποιούμε;
