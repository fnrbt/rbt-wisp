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
    ["release-desktop"] = function(ctx)
        local version = assert(string.match(ctx.ref_name, "^refs/tags/(v%d+%.%d+%.%d+[%w%.%-]*%-desktop%.%d+)$"))
        return {
            output = "release",
            base = "set -euo pipefail; bash pdfviewer/package-app.sh " .. version .. " /workspace/build-output",
            packages = {
                read = { { registry = "41021897", ecosystem = "nuget" } },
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
