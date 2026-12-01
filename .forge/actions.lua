local publish = [[set -euo pipefail; python3 .forge/publish]]

return {
    select = function(ctx)
        if string.match(ctx.ref_name, "^refs/tags/v%d+%.%d+%.%d+[%w%.%-]*%-desktop%.%d+$") then
            return { "release-desktop" }
        end
        if string.match(ctx.ref_name, "^refs/tags/v%d+%.%d+%.%d+") then
            return { "publish" }
        end
        return {}
    end,
    ["release-desktop"] = function(_)
        return {
            output = "package",
            base = "set -euo pipefail; python3 .forge/publish-desktop",
            packages = {
                read = { { registry = "41021897", ecosystem = "nuget" } },
                publish = { { registry = "41021897", ecosystem = "nuget", mode = "explicit", prefix = "Rbt.Wisp" } },
            },
        }
    end,
    publish = function(_)
        return {
            output = "package",
            base = publish,
            packages = {
                -- Restores the Rbt dependencies through the sandbox's gateway.
                read = {
                    { registry = "41021897", ecosystem = "nuget" },
                },
                publish = {
                    { registry = "41021897", ecosystem = "nuget", mode = "explicit", prefix = "Rbt.Wisp" },
                },
            },
        }
    end,
}
