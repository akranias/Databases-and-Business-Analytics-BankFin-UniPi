# =====================================================================
#  Εβδομάδα 9 · Η R συναντά την SQL
#  Βάσεις Δεδομένων και Επιχειρηματική Αναλυτική · Πανεπιστήμιο Πειραιώς
#  Βάση: UniStyleDB (φανταστικά δεδομένα, για εκπαιδευτική χρήση)
# =====================================================================
#  Μία φορά: install.packages(c("DBI", "odbc", "dplyr"))
#  ΕΡΓΑΣΤΗΡΙΟ: τρέξτε πρώτα το UniStyleDB_temp_tables.sql στο SSMS, αφήστε
#  το παράθυρο ανοιχτό και γράψτε ## μπροστά από κάθε πίνακα (π.χ. ##Orders).

library(DBI)
library(dplyr)

odbc::odbcListDrivers()          # ποιος οδηγός είναι εγκατεστημένος;

con <- dbConnect(
  odbc::odbc(),
  Driver   = "ODBC Driver 18 for SQL Server",   # αντιγράψτε το όνομα από την odbcListDrivers()
  Server   = "localhost",                       # ή ".\\SQLEXPRESS"
  Database = "UniStyleDB",                      # εργαστήριο: "tempdb"
  Trusted_Connection     = "Yes",
  TrustServerCertificate = "Yes")

dbListTables(con)

# ---- dbGetQuery: SQL μέσα από την R ----------------------------------
channels <- dbGetQuery(con, "
  SELECT YEAR(OrderDate) AS SalesYear, Channel, COUNT(*) AS NumOrders
  FROM Orders
  WHERE Status = 'Delivered'
  GROUP BY YEAR(OrderDate), Channel
  ORDER BY SalesYear, Channel")
channels

# ---- Οι πίνακες που θα χρειαστούμε -----------------------------------
products  <- dbGetQuery(con, "SELECT * FROM Products")
customers <- dbGetQuery(con, "
  SELECT CustomerID, FirstName, LastName, Gender,
         2025 - YEAR(BirthDate) AS Age
  FROM Customers")
sales <- dbGetQuery(con, "
  SELECT p.Category, YEAR(o.OrderDate) AS SalesYear,
         ROUND(i.Quantity * i.UnitPrice * (1 - i.DiscountPct), 2) AS NetAmount
  FROM OrderItems i
  JOIN Orders   o ON o.OrderID   = i.OrderID
  JOIN Products p ON p.ProductID = i.ProductID
  WHERE o.Status = 'Delivered'")
nrow(sales)                                         # 4.806

# ---- SQL → dplyr -----------------------------------------------------
products |>
  filter(ListPrice > 100) |>
  select(ProductName, Category, ListPrice) |>
  arrange(desc(ListPrice))

sales |>
  filter(SalesYear == 2025) |>
  group_by(Category) |>
  summarise(Lines = n(), Revenue = sum(NetAmount)) |>
  arrange(desc(Revenue))

# ---- NULL = NA --------------------------------------------------------
mean(customers$Age)                   # NA !
mean(customers$Age, na.rm = TRUE)     # ≈ 45.16

# =====================================================================
#  ΕΡΓΑΣΤΗΡΙΟ
# =====================================================================
# Άσκηση 1 · Η πρώτη σύνδεση
#   α) dbConnect   β) customers: nrow() = 400   γ) channels   δ) sales: 4.806 γραμμές

# Άσκηση 2 · Μετάφραση με τη βοήθεια του AI (SQL και dplyr — ίδιο αποτέλεσμα;)
#   Q1 Προϊόντα με τιμή > 100 €, από το ακριβότερο
#   Q2 Πλήθος παραγγελιών ανά πελάτη — μαζί με τους πελάτες χωρίς παραγγελίες
#   Q3 Μέση αξία παραγγελίας 2025 ανά κανάλι (μόνο Delivered)

# Άσκηση 3 · Βρείτε το λάθος του AI (δείτε τη διαφάνεια 20)

dbDisconnect(con)
