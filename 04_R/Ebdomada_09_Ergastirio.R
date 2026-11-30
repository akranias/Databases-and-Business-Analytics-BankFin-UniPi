# =====================================================================
#  Εβδομάδα 9 · Η R συναντά την SQL · ΕΚΔΟΣΗ ΕΡΓΑΣΤΗΡΙΟΥ (πίνακες ##)
#  Βάσεις Δεδομένων και Επιχειρηματική Αναλυτική · Πανεπιστήμιο Πειραιώς
#  Στο εργαστήριο ΔΕΝ υπάρχει η βάση UniStyleDB. Δουλεύουμε με τους
#  προσωρινούς πίνακες ## που φτιάχνει το SSMS.
#  (Στο laptop σας, με τη UniStyleDB, χρησιμοποιήστε το Ebdomada_09.R)
# =====================================================================
#  ΒΗΜΑ 1 · SSMS: ανοίξτε το UniStyleDB_temp_tables.sql → Execute (F5)
#           και ΜΗΝ κλείσετε το SSMS — αν κλείσει, οι πίνακες ## χάνονται.
#  ΒΗΜΑ 2 · RStudio: τρέξτε αυτό το script από την αρχή, γραμμή-γραμμή.

# install.packages(c("DBI", "odbc", "dplyr"))   # μία φορά (βγάλτε το # αν χρειαστεί)
library(DBI)
library(dplyr)

# ---- Σύνδεση (τρέξτε το όπως είναι) ----------------------------------
# Βρίσκει μόνο του ποιος driver υπάρχει στον υπολογιστή
drv <- c("ODBC Driver 18 for SQL Server", "ODBC Driver 17 for SQL Server", "SQL Server")
drv <- drv[drv %in% odbc::odbcListDrivers()$name][1]
drv                                   # ποιος βρέθηκε

srv <- "localhost"                    # αν στο SSMS γράφει .\SQLEXPRESS → ".\\SQLEXPRESS"

if (drv == "SQL Server") {            # ο παλιός driver των Windows
  con <- dbConnect(odbc::odbc(), Driver = drv, Server = srv,
                   Trusted_Connection = "Yes")
} else {
  con <- dbConnect(odbc::odbc(), Driver = drv, Server = srv,
                   Trusted_Connection = "Yes", TrustServerCertificate = "Yes")
}
# ΣΗΜΕΙΩΣΗ: δεν βάζουμε Database — στο εργαστήριο δεν υπάρχει UniStyleDB.

# ---- Έλεγχος ------------------------------------------------------------
dbGetQuery(con, "SELECT COUNT(*) AS n FROM ##Customers")      # 400
# «Invalid object name '##Customers'» → ξανατρέξτε το script στο SSMS
# «server was not found» → αλλάξτε το srv σε ό,τι γράφει το SSMS
dbGetQuery(con, "SELECT @@SERVERNAME AS server")              # ίδιο με το SSMS;

# ---- dbGetQuery: SQL μέσα από την R --------------------------------------
channels <- dbGetQuery(con, "
  SELECT YEAR(OrderDate) AS SalesYear, Channel, COUNT(*) AS NumOrders
  FROM ##Orders
  WHERE Status = 'Delivered'
  GROUP BY YEAR(OrderDate), Channel
  ORDER BY SalesYear, Channel")
channels                                # App 334/543 · Web 904/844

# ---- Οι πίνακες που θα χρειαστούμε --------------------------------------
products  <- dbGetQuery(con, "SELECT * FROM ##Products")
orders    <- dbGetQuery(con, "SELECT * FROM ##Orders")
customers <- dbGetQuery(con, "
  SELECT CustomerID, FirstName, LastName, Gender,
         2025 - YEAR(BirthDate) AS Age
  FROM ##Customers")
nrow(customers)                         # 400

sales <- dbGetQuery(con, "
  SELECT p.Category, YEAR(o.OrderDate) AS SalesYear,
         ROUND(i.Quantity * i.UnitPrice * (1 - i.DiscountPct), 2) AS NetAmount
  FROM ##OrderItems i
  JOIN ##Orders   o ON o.OrderID   = i.OrderID
  JOIN ##Products p ON p.ProductID = i.ProductID
  WHERE o.Status = 'Delivered'")
nrow(sales)                             # 4806

# ---- SQL → dplyr (ίδιο με το laptop από εδώ και κάτω) --------------------
products |>
  filter(ListPrice > 100) |>
  select(ProductName, Category, ListPrice) |>
  arrange(desc(ListPrice))              # 7 προϊόντα, πρώτο Bomber Jacket

sales |>
  filter(SalesYear == 2025) |>
  group_by(Category) |>
  summarise(Lines = n(), Revenue = sum(NetAmount)) |>
  arrange(desc(Revenue))                # Jackets 301 γραμμές

# ---- NULL = NA ------------------------------------------------------------
mean(customers$Age)                     # NA !
mean(customers$Age, na.rm = TRUE)       # ≈ 45.16


# =====================================================================
#  ΣΧΕΔΙΟ Β · Αν η σύνδεση δεν γίνεται με τίποτα
#  Φτιάχνει ΤΑ ΙΔΙΑ customers, products, orders, sales από τα CSV του
#  εργαστηρίου R (φάκελος UniStyle_CSV). Μετά συνεχίζετε κανονικά από το
#  «SQL → dplyr» και τις ασκήσεις 2–3.
# =====================================================================
# setwd(...)  ή  Session → Set Working Directory → To Source File Location
# customers <- read.csv("Customers.csv", na.strings = "")
# customers$Age <- 2025 - as.numeric(substr(customers$BirthDate, 1, 4))
# products  <- read.csv("Products.csv")
# orders    <- read.csv("Orders.csv")
# items     <- read.csv("OrderItems.csv")
# sales <- items |>
#   inner_join(orders,   by = "OrderID") |>
#   inner_join(products, by = "ProductID") |>
#   filter(Status == "Delivered") |>
#   mutate(SalesYear = as.numeric(substr(OrderDate, 1, 4)),
#          NetAmount = round(Quantity * UnitPrice * (1 - DiscountPct), 2)) |>
#   select(Category, SalesYear, NetAmount)
# nrow(sales)                           # 4806


# =====================================================================
#  ΑΣΚΗΣΕΙΣ
# =====================================================================
# Άσκηση 1 · Η πρώτη σύνδεση (έγινε παραπάνω)
#   α) σύνδεση   β) nrow(customers) = 400   γ) channels   δ) nrow(sales) = 4806

# Άσκηση 2 · Μετάφραση με τη βοήθεια του AI (SQL και dplyr — ίδιο αποτέλεσμα;)
#   Στο AI γράψτε: «SQL Server, προσωρινοί πίνακες ##Orders, ##OrderItems,
#   ##Customers, ##Products» — και δώστε τις στήλες.
#   Q1 Προϊόντα με τιμή > 100 €, από το ακριβότερο         → 7 προϊόντα
#   Q2 Πλήθος παραγγελιών ανά πελάτη — μαζί με όσους δεν έχουν → 400 γραμμές, 71 με 0
#   Q3 Μέση αξία παραγγελίας 2025 ανά κανάλι (Delivered)    → App ≈ 127,71 · Web ≈ 122,59


# Άσκηση 3 · Βρείτε το λάθος του AI (διαφάνεια 23)
#   Στο εργαστήριο η απάντηση 1 τρέχει με ## (FROM ##Orders o JOIN ##Customers c …)


dbDisconnect(con)
