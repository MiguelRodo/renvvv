# Offline fixtures must not bootstrap tools from GitHub. Engine tests override locally.
old_backend_options <- options(renvvv.provision_renv = FALSE)
