# Renders one dashboard template for the environment in $env.
# Used by push-dashboards.sh and by local/docker-compose.yml.
.metadata.name += "-" + $env
| .spec.uid += "-" + $env
| .spec.title += " (" + $env + ")"
| .spec.tags += [$env]
| .spec.templating.list |= map(select(.name != "env"))
| walk(if type == "string" then gsub("\\$env\\b"; $env) else . end)
