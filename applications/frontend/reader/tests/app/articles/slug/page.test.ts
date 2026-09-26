/**
 * @vitest-environment node
 */
import { describe, it, expect, vi } from "vitest";
import { dynamic } from "../../../../src/app/articles/[slug]/page";

vi.mock("react", () => ({
  cache: <T extends (...args: unknown[]) => unknown>(fn: T) => fn,
}));

vi.mock("@/actions/tag", () => ({
  findAllTags: vi.fn(),
}));

vi.mock("@shared/components/global/mdx", () => ({
  MDXRenderer: vi.fn(),
  generateTOC: vi.fn(),
}));

vi.mock("@shared/components/templates/article", () => ({
  ArticleIndex: vi.fn(),
}));

vi.mock("@/actions/view", () => ({
  incrementViewCount: vi.fn(),
}));

vi.mock("@/actions/article", () => ({
  findBySlug: vi.fn(),
  createTableOfContents: vi.fn(),
}));

describe("/articles/[slug] page", () => {
  describe("dynamic", () => {
    it("記事詳細をリクエストごとにレンダリングする", () => {
      expect(dynamic).toBe("force-dynamic");
    });
  });
});
