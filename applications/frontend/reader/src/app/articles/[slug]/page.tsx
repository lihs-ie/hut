import { findAllTags } from "@/actions/tag";
import { MDXRenderer } from "@shared/components/global/mdx";
import { ArticleIndex } from "@shared/components/templates/article";
import {
  createTableOfContents,
  findBySlug,
} from "@/actions/article";
import { incrementViewCount } from "@/actions/view";

export const dynamic = "force-dynamic";

type Props = {
  params: Promise<{ slug: string }>;
};

export default async function ArticleDetailPage(props: Props) {
  const params = await props.params;

  return (
    <ArticleIndex
      slug={params.slug}
      article={{
        findAllTags,
        findBySlug,
        renderer: MDXRenderer,
        incrementViewCount,
      }}
      sidebar={{
        createTableOfContents,
      }}
    />
  );
}
