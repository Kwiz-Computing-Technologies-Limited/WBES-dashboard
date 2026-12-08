# app/logic/informal_places.R
# Where the informal surveys were done: the map position of each surveyed city
# (approximate city centres, public geographic knowledge, not survey data) and
# the name the dashboard shows for it.

#' Map coordinates of the cities the informal surveys cover
#' @export
INFORMAL_CITY_COORDS <- data.frame(
  city = c(
    "Herat", "Jalalabad", "Kabul", "Kandahar", "Mazar-E-Sharif",
    "Chittagong MA", "Cox's Bazar", "Dhaka MA",
    "Battambang", "Phnom Penh", "Siemreap", "Sihanoukville",
    "Bangui", "Berberati",
    "Bukavu", "Bunia", "Goma", "Kananga", "Kinshasa", "Kisangani", "Lubumbashi", "Matadi", "Mbuji-Mayi",
    "Accra", "Kumasi", "Tamale",
    "Hyderabad", "Jaipur", "Kochi", "Ludhiana", "Mumbai", "Sehore", "Surat", "Tezpur", "Varanasi",
    "Denpasar (Bali)", "Jakarta DKI (Java)", "Makassar (Sulawesi)", "Medan (Sumatra)",
    "Pontianak (Kalimantan)", "Surabaya (Java)",
    "Baghdad", "Basrah", "Najaf", "Sulaymaniyah",
    "Pakse", "Vientiane",
    "Beira", "Maputo", "Nampula",
    "Biratnagar", "Birgunj", "Butwal", "Dhankuta", "Janakpur", "Kathmandu", "Nepalgunj", "Pokhara",
    "Lima", "Trujillo",
    "STP",
    "Bosaso", "Mogadishu",
    "Batticaloa", "Colombo", "Gampaha", "Jaffna", "Kandy", "Matara",
    "Khartoum", "Omdurman", "Port Sudan",
    "Dar es Salaam",
    "Aden",
    "Kitwe", "Lusaka", "Ndola",
    "Harare"
  ),
  lat = c(
    34.35, 34.43, 34.53, 31.61, 36.71,
    22.36, 21.43, 23.81,
    13.10, 11.56, 13.36, 10.63,
    4.39, 4.26,
    -2.51, 1.56, -1.68, -5.90, -4.32, 0.52, -11.66, -5.82, -6.14,
    5.60, 6.69, 9.40,
    17.39, 26.91, 9.93, 30.90, 19.08, 23.20, 21.17, 26.63, 25.32,
    -8.65, -6.21, -5.15, 3.59, -0.03, -7.25,
    33.31, 30.51, 32.03, 35.56,
    15.12, 17.97,
    -19.84, -25.97, -15.12,
    26.45, 27.01, 27.70, 26.98, 26.73, 27.72, 28.05, 28.21,
    -12.05, -8.11,
    0.34,
    11.28, 2.05,
    7.73, 6.93, 7.09, 9.66, 7.29, 5.95,
    15.50, 15.64, 19.62,
    -6.79,
    12.79,
    -12.80, -15.39, -12.97,
    -17.83
  ),
  lng = c(
    62.20, 70.45, 69.17, 65.71, 67.11,
    91.78, 92.01, 90.41,
    103.20, 104.92, 103.86, 103.50,
    18.56, 15.79,
    28.86, 30.25, 29.22, 22.42, 15.31, 25.19, 27.48, 13.46, 23.59,
    -0.19, -1.62, -0.84,
    78.49, 75.79, 76.27, 75.86, 72.88, 77.08, 72.83, 92.80, 82.97,
    115.22, 106.85, 119.43, 98.67, 109.33, 112.75,
    44.36, 47.78, 44.35, 45.44,
    105.80, 102.63,
    34.84, 32.57, 39.27,
    87.27, 84.88, 83.45, 87.34, 85.93, 85.32, 81.62, 83.99,
    -77.04, -79.03,
    6.73,
    49.18, 45.32,
    81.69, 79.86, 79.99, 80.03, 80.63, 80.54,
    32.56, 32.48, 37.22,
    39.21,
    45.03,
    28.21, 28.32, 28.64,
    31.05
  ),
  stringsAsFactors = FALSE
)

#' The name the dashboard shows for a surveyed city
#'
#' The raw file abbreviates a few (Dhaka MA is Dhaka's metropolitan area; the
#' Sao Tome and Principe survey covers the islands' urban areas as one place,
#' "STP"). The rest are used as recorded.
#'
#' @param city City names as in the raw file
#' @return Character vector
#' @export
city_label <- function(city) {
  out <- city
  out[city == "STP"] <- "Sao Tome and Principe (urban areas)"
  out <- sub(" MA$", " (metropolitan area)", out)
  out <- sub("^Jakarta DKI \\(Java\\)$", "Jakarta (Java)", out)
  out
}
