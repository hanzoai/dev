import { createFileRoute } from "@tanstack/react-router";

import { FreehandEvalsPage } from "../components/evals/FreehandEvalsPage";

export const Route = createFileRoute("/_chat/evals")({
  component: FreehandEvalsPage,
});
