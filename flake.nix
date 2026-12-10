{
  outputs =
    {
      self,
      ...
    }:
    let
      inputs = import ./.tack { };
    in
    {
      nixosConfigurations = {
        iso = inputs.iso.nixosConfigurations.default;
        vps = inputs.vps.nixosConfigurations.default;
        nova = inputs.nova.nixosConfigurations.default;
      };

      checks.x86_64-linux = {
        vps = inputs.vps.checks.x86_64-linux.default;
      };

      packages = inputs.nova.outputs.packages;

      formatter = import ./formatter.nix { inherit inputs; };
    };
}
