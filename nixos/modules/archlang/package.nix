# ArchLang - floor plans as code: CLI (archlang/arch) + MCP server (archlang-mcp)
# Built from the upstream npm monorepo (no flake upstream): the compiler at the root,
# the MCP server in packages/mcp, which links to it as a workspace.
{
  lib,
  buildNpmPackage,
  nodejs,
  src,
}:

buildNpmPackage {
  pname = "archlang";
  version = (lib.importJSON "${src}/package.json").version;
  inherit src nodejs;

  # Bump with the flake input: set lib.fakeHash, rebuild, copy the "got:" hash here
  npmDepsHash = "sha256-tif0upPQRAJz34vyweK/7AtQWlDgGGBxag7Ujj/5hA8=";

  # No postinstall downloads (playwright, electron...): only the compiler and the MCP server are built
  npmFlags = [ "--ignore-scripts" ];
  makeCacheWritable = true;

  buildPhase = ''
    runHook preBuild
    npm run build
    npm -w packages/mcp run build
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    npm prune --omit=dev --ignore-scripts
    lib=$out/lib/archlang
    mkdir -p $lib/packages/mcp $out/bin
    cp -r package.json dist node_modules $lib/
    cp -r packages/mcp/package.json packages/mcp/dist $lib/packages/mcp/
    # Links to the workspaces not installed (playground, docs-site, editors...)
    find $lib/node_modules -xtype l -delete
    makeWrapper ${nodejs}/bin/node $out/bin/archlang --add-flags $lib/dist/cli.js
    ln -s archlang $out/bin/arch
    makeWrapper ${nodejs}/bin/node $out/bin/archlang-mcp --add-flags $lib/packages/mcp/dist/server.js
    runHook postInstall
  '';

  meta = {
    description = "Floor plans as code: compiler, CLI and MCP server";
    homepage = "https://archlang.uk";
    license = lib.licenses.mit;
    mainProgram = "archlang";
  };
}
