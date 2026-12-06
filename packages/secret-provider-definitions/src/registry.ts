import { makeSecretProviderDefinitionRegistry } from "@hanzo/dev-secret-provider-core/shared/definition";
import * as OnePassword from "@hanzo/dev-secret-provider-onepassword/shared/definition";

export const builtInSecretProviderDefinitions = makeSecretProviderDefinitionRegistry([
  OnePassword.definition,
]);
