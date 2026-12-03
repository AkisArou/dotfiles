// NTS's GitHub conventions, ported from its v1 configuration: how its open issues
// (every one, read by the kit's openIssues) become tasks, ordered by its plan.
import type { Issue } from "@signalbox/kit/shared/protocol";
import type { ListedIssue } from "@signalbox/kit/project/github-tasks";

export function projectIssues(listed: readonly ListedIssue[], plan: string): Issue[] {
  const byNumber = new Map(listed.map((issue) => [issue.number, issue]));
  const labelsOf = (issue: ListedIssue) => issue.labels.map((label) => label.name);
  const order = [...plan.matchAll(/#(\d+)\b/g)].map((match) => Number(match[1]));
  const rank = (number: number) => {
    const index = order.indexOf(number);
    return index < 0 ? Number.MAX_SAFE_INTEGER : index;
  };
  const projected = listed
    .filter((issue) => {
      const labels = labelsOf(issue);
      if (labels.includes("kind:parent") || labels.includes("signalbox:state")) return false;
      // Groups with no open child must remain visible, even before tasks are scoped.
      return (
        !labels.includes("kind:group") ||
        !listed.some((child) => child.parent?.number === issue.number)
      );
    })
    .map((issue) => {
      const labels = labelsOf(issue);
      const ancestors: ListedIssue[] = [];
      const seen = new Set([issue.number]);
      let parent = issue.parent;
      while (parent && !seen.has(parent.number)) {
        seen.add(parent.number);
        const ancestor = byNumber.get(parent.number);
        if (!ancestor) break;
        ancestors.push(ancestor);
        parent = ancestor.parent;
      }
      const group = ancestors.find((ancestor) => labelsOf(ancestor).includes("kind:group"));
      const stream = ancestors.find((ancestor) => labelsOf(ancestor).includes("kind:parent"));
      const state = labels.includes("state:needs-user")
        ? "needs-user"
        : labels.includes("in-progress")
          ? "in_progress"
          : labels.includes("state:held") || labels.includes("hold:all")
            ? "held"
            : labels.includes("state:parked")
              ? "parked"
              : labels.includes("kind:group")
                ? "group"
                : labels.includes("task")
                  ? "ready"
                  : "unscoped";
      const blockers = /^\s*blocked by:\s*(.+)$/im.exec(issue.body)?.[1] ?? "";
      const owner =
        labels.find((label) => label.startsWith("agent:"))?.slice(6) ??
        issue.assignees.map((assignee) => assignee.login).join(", ");
      return {
        id: String(issue.number),
        number: issue.number,
        title: issue.title,
        body: issue.body,
        url: issue.url,
        labels,
        state,
        area: labels.find((label) => label.startsWith("area:"))?.slice(5) ?? "unassigned",
        stream: stream?.title ?? issue.parent?.title ?? "Unsorted",
        streamNumber: stream?.number ?? null,
        group: group?.title ?? (labels.includes("kind:group") ? issue.title : ""),
        assignees: issue.assignees.map((assignee) => assignee.login),
        owner: owner || null,
        blockedBy: [...blockers.matchAll(/#(\d+)/g)].map((match) => Number(match[1])),
        parent: issue.parent ? { ...issue.parent } : null,
        progress: issue.subIssuesSummary ? { ...issue.subIssuesSummary } : null,
        streamRank: stream
          ? rank(stream.number)
          : issue.parent
            ? rank(issue.parent.number)
            : Number.MAX_SAFE_INTEGER,
      };
    });
  return projected
    .sort((a, b) => a.streamRank - b.streamRank || a.group.localeCompare(b.group))
    .map(({ streamRank: _, ...issue }) => issue);
}
