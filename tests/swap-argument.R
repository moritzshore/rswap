# SWAP 4.2 reads only 32 bytes of the command-line argument.
argument <- rswap:::swap_file_argument
short <- "project/rswap/swap_mod.swp"
limit <- "dotnuvele_base/rswap/swap_mo.swp"
reported <- "dotnuvele_base/rswap/swap_mod.swp"
longest <- "dotnuvele_base/rswap/swap_mod123.swp"

stopifnot(
  identical(argument(short), short),
  identical(argument(limit), limit),
  identical(argument(reported), "dotnuvele_base/rswap/swap_mod"),
  identical(argument(longest), "dotnuvele_base/rswap/swap_mod123")
)

for (path in c("dotnuvele_base/rswap/swap_mod1234.swp",
               "dotnuvele_base/rswap/swap_mod.txt",
               "dotnuvele_base/rswap/swap.swp.swp")) {
  stopifnot(inherits(try(argument(path), silent = TRUE), "try-error"))
}
