## Dec 2026 compat fix: retry HITS scores only when ARPACK fails to converge; NA if the retry also fails (logged)
.arpack_retry <- 0; .arpack_na <- 0
safe_hits <- function(g, type) {
  f <- if (type == "hub") igraph::hub_score else igraph::authority_score
  r <- tryCatch(f(g)$value, error = function(e) NULL)
  if (is.null(r)) {
    .arpack_retry <<- .arpack_retry + 1
    cat(sprintf("ARPACK retry: %s z=%d i=%d n=%d m=%d\n", type, as.integer(get0("z", ifnotfound = NA)), as.integer(get0("i", ifnotfound = NA)), igraph::vcount(g), igraph::ecount(g)))
    r <- tryCatch(f(g, options = list(maxiter = 100000, ncv = min(igraph::vcount(g), 20)))$value, error = function(e) NULL)
    if (is.null(r)) { .arpack_na <<- .arpack_na + 1; cat("  -> still failed, set to NA\n"); r <- NA_real_ }
  }
  r
}
# ------------------------------- #
#    Strategic rebel movements    #
# ------------------------------- #

memory.limit(size = 1e10)



unlink("GED", recursive = TRUE)
unlink("GED_violence_1", recursive = TRUE)
unlink("GED_violence_3", recursive = TRUE)


dim_net <- 1  # 1D grid
nei <- 1  # Each vertex is connected to 2 nearest neighbors

net_objects_to_loop <- readRDS("data_for_analysis/all_movements_v2.rds")
net_objects_to_loop <- arrange(
  net_objects_to_loop, 
  actorid, -range
) %>% distinct(
  actorid, .keep_all = T
) 
all_data <- list()
for (z in 1:nrow(net_objects_to_loop))
{
  #cat(paste0("\r         "))
  temp_file <- readRDS(paste0("GED_save/", net_objects_to_loop$file_name[z], "/network/networked_data.rds"))  
  n <- igraph::vcount(temp_file[[length(temp_file)]])  # Number of vertices
  p <- net_objects_to_loop$density[z]  # Probability of connection
  if (p > 0)
  {
    m <- round(p * n)
    m <- ifelse(m == 0, 1, m)
    transitivity_loop_er <- c()
    deg_cent_er          <- c()
    hub_score_er         <- c()
    auth_score_er        <- c()
    
    transitivity_loop_ws <- c()
    deg_cent_ws          <- c()
    hub_score_ws         <- c()
    auth_score_ws        <- c()
    
    transitivity_loop_ba <- c()
    deg_cent_ba          <- c()
    hub_score_ba         <- c()
    auth_score_ba        <- c()
    
    set.seed(1)
    # Generate an Erdős-Rényi random graph
    for (i in 1:100)
    {
    
      g_er <- erdos.renyi.game(n, p, directed = FALSE)
      transitivity_loop_er[i] <- transitivity(g_er)
      deg_cent_er[i]          <- centralization.degree(g_er, normalized = TRUE)$centralization
      auth_score_er[i]        <- safe_hits(g_er, "auth")
      hub_score_er[i]         <- safe_hits(g_er, "hub")
      
      g_ws <- watts.strogatz.game(dim_net, n, nei, p)
      g_ba <- barabasi.game(n, m, directed = FALSE)
      num_edges <- ecount(g_ws)
      num_edges_to_delete <- rbinom(1, num_edges, prob =  (1 - p))
      
      # Generate random indices to select edges for deletion
      edges_to_delete <- sample(1:num_edges, num_edges_to_delete)
      g_ws <- delete_edges(g_ws, edges_to_delete)
      transitivity_loop_ws[i] <- transitivity(g_ws)
      deg_cent_ws[i]          <- centralization.degree(g_ws, normalized = TRUE)$centralization
      auth_score_ws[i]        <- safe_hits(g_ws, "auth")
      hub_score_ws[i]         <- safe_hits(g_ws, "hub")
      
      num_edges <- ecount(g_ba)
      num_edges_to_delete <- rbinom(1, num_edges, prob =  (1 - p))
      # Generate random indices to select edges for deletion
      edges_to_delete <- sample(1:num_edges, num_edges_to_delete)
      g_ba <- delete_edges(g_ba, edges_to_delete)
      
      transitivity_loop_ba[i] <- transitivity(g_ba)
      deg_cent_ba[i]          <- centralization.degree(g_ba, normalized = TRUE)$centralization
      auth_score_ba[i]        <- safe_hits(g_ba, "auth")
      hub_score_ba[i]         <- safe_hits(g_ba, "hub")
    } 
    
    
    all_data[[length(all_data) + 1]] <- data.frame(
      group = net_objects_to_loop$group[z],
      transitivity = net_objects_to_loop$transitivity[z],
      degree_centralization = net_objects_to_loop$degree_centralization[z],
      authority_score = net_objects_to_loop$authority_score[z],
      hub_score = net_objects_to_loop$hub_score[z],
      nodes = n, 
      edges = net_objects_to_loop$edges[z],
      density = net_objects_to_loop$density[z],
      
      transitivity_er = transitivity_loop_er,
      deg_cent_er = deg_cent_er,
      auth_score_er = auth_score_er,
      hub_score_er = deg_cent_er,
      
      transitivity_ws = transitivity_loop_ws,
      deg_cent_ws = deg_cent_ws,
      auth_score_ws = auth_score_er,
      hub_score_ws = deg_cent_ws,
      
      transitivity_ba = transitivity_loop_ba,
      deg_cent_ba = deg_cent_ba,
      auth_score_ba = auth_score_ba,
      hub_score_ba = deg_cent_ba
    )
  }
  cat(paste0("\rPct done: ", round(z/nrow(net_objects_to_loop),2) * 100, "%.   "))
}

simulation_data <- do.call(bind_rows, all_data)
simulation_data <- distinct(simulation_data)
for (i in 1:ncol(simulation_data))
{
  simulation_data[,i] <- ifelse(is.na(simulation_data[,i]), 0, simulation_data[,i])
}
saveRDS(simulation_data, file = "data_for_analysis/network_simulations.rds")
cat(sprintf("ARPACK summary: retries=%d NA=%d\n", .arpack_retry, .arpack_na))
