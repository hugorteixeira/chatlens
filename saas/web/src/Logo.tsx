import { MessageSquare } from "lucide-react";

export function Logo({
  light = false,
  compact = false,
}: {
  light?: boolean;
  compact?: boolean;
}) {
  return (
    <div
      className={`brand ${light ? "light" : ""} ${compact ? "compact" : ""}`}
    >
      <span className="brand-icon">
        <MessageSquare size={compact ? 16 : 21} />
        <i />
      </span>
      <span>
        chatlens<span className="brand-dot">.</span>
      </span>
    </div>
  );
}
