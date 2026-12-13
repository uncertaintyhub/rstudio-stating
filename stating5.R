# Diese Datei ist als Hilfe zur Übung gedacht
#
# Nutzen Sie Kommentare (# ...) um Notizen zu ergänzen
#
# Befehle zeilenweise mit STRG+Enter ausführen (in R-Studio)


# Aufgabe 5 (Übungblatt 4)
#
# Beispielfunktionen 
pnorm(0.3, mean = -1, sd = 2) # Verteilungsfunktion Phi(0.3) zu N(-1,2^2)
qnorm(0.95, mean = -1, sd = 2) # Quantilsfunktion z(0.95) zu N(-1,2^2)
# Ende Aufgabe 5


# Aufgabe 1 (Übungsblatt 5)
#
# Datensatz einlesen
kg <- read.table(file="./koerpergroesse.txt",
                 stringsAsFactors=TRUE)
# Spalten als eigenständige Variablen bekannt machen
attach(kg)
kg
# verschiedene Grafiken
boxplot(groesse)  # einfacher Boxplot
boxplot(groesse, notch=TRUE)  # gekerbter Boxplot
boxplot(groesse~geschlecht)  # parallele Boxplots nach Geschlecht
boxplot(groesse~geschlecht, col="gray",
        xlab="Geschlecht", ylab="Körpergroesse")
        # parallele Boxplots nach Geschlecht, koloriert und beschriftet
boxplot(groesse~stg, col="green",
        xlab="Studiengang", ylab="Körpergroesse")
        # parallele Boxplots nach Studiengang,koloriert und beschriftet
stripchart(groesse)  # einfaches Punktdiagramm
stripchart(groesse, method="stack")  # gestapeltes Punktdiagramm
stripchart(groesse, method="jitter")  # verzittertes Punktdiagrammx
stripchart(groesse~geschlecht, method="stack",
           xlab="Körpergroesse", ylab="Geschlecht", vertical=TRUE)
           # verzittertes Punktdiagramm
hist(groesse, col="green", xlab="Körpergroesse [cm]",
     ylab="absolute Häufigkeit", main="Gesamt")
     # Histogramm der Körpergröße für alle Studierende
hist(groesse[geschlecht=="w"], col="pink", xlab="Körpergroesse [cm]",
     ylab="absolute Häufigkeit", main="Weibliche Studierende")
     # Histogramm der Körpergröße für die weiblichen Studierenden
hist(groesse[geschlecht=="m"], col="lightblue", xlab="Körpergroesse [cm]",
     ylab="absolute Häufigkeit", main="Männliche Studierende")
     # Histogramm der Körpergröße für die männlichen Studierenden
barplot(table(geschlecht))
     # Balkendiagramm der Häufigkeiten weiblicher und männlicher Studierender
barplot(table(geschlecht, stg))
     # weiblicher und männlicher Studierender nach Studiengang
mosaicplot(table(stg, geschlecht), main="Mosaikplot")
     # Mosaikplot für die Merkmale Studiengang und Geschlecht
# Ende Aufgabe 1


# Aufgabe 4 (Übungsblatt 5)
zaehler <- c(134, 227, 252, 49, 53, 293, 51, 86, 80, 215, 470, 98)
# Ende Aufgabe 4


# Aufgabe 5 (Übungsblatt 5)
kondensator <- c(4.40, 4.56, 4.31, 4.40, 4.31, 4.71, 4.42, 4.43, 4.40, 4.54,
                 4.60, 4.48, 4.40, 4.36, 4.35, 4.42, 4.65, 4.56, 4.50, 4.45)
mean(kondensator)
var(kondensator)
sd(kondensator)
t.test(x=kondensator, conf.level = 0.95)$conf.int
# Zweiseitiges KI der Form [a,b] bei unbekannter Varianz:
x <- kondensator
n <- length(x)
alpha <- 0.10
c((n-1)*var(x)/qchisq((1-alpha)/2,n-1), (n-1)*var(x)/qchisq(alpha/2,n-1))
# Ende Aufgabe 5


# Aufgabe 6 (Übungsblatt 5)
binom.test(x=108, n=2000, conf.level=0.96)$conf.int  # Clopper-Pearson
prop.test(x=108, n=2000, conf.level = 0.96, correct = FALSE)$conf.int  # Wilson
# Ende Aufgabe 6


# Aufgabe 7 (Übungsblatt 5)
verbrauch <- c(7.8, 10.2, 9.5, 4.9, 9.2, 10.1, 6.2,
               7.3, 13.4, 9.1, 7.4, 8.3, 8.9, 5.8)
install.packages("BSDA")  # falls nötig für nachfolgende Tests
library(BSDA)  # falls nötig für nachfolgende Tests
z.test(x=verbrauch, sigma.x=2, conf.level = 0.9)$conf.int
# Ende Aufgabe 7