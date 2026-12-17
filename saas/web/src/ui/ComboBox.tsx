import { useLayoutEffect, useRef, useState } from "react";
import { Check, ChevronDown, Search, type LucideIcon } from "lucide-react";
import "./combobox.css";

type Choice = {
  id: string;
  label: string;
  detail?: string;
  tag?: string;
  tags?: string[];
  pendingTag?: string;
  disabled?: boolean;
};

type Props = {
  id: string;
  label: string;
  listLabel: string;
  items: Choice[];
  value: string;
  onChange: (id: string) => void;
  placeholder: string;
  icon?: LucideIcon;
  disabled?: boolean;
};

function OptionTags({ item }: { item: Choice }) {
  if (!item.tags?.length && !item.pendingTag) return null;
  return (
    <span className="combo-tags">
      {item.tags?.map((tag) => (
        <span key={tag}>{tag}</span>
      ))}
      {item.pendingTag && (
        <span className="combo-pending">{item.pendingTag}</span>
      )}
    </span>
  );
}

function normalize(text: string) {
  return text.normalize("NFD").replace(/\p{M}/gu, "").toLowerCase().trim();
}

// Keep the list inside both the dialog and the visible area above a phone keyboard.
function useListPlacement(open: boolean) {
  const control = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    const anchor = control.current;
    if (!open || !anchor) return;
    const dialog = anchor.closest("dialog");
    const viewport = window.visualViewport;
    const menu = anchor.querySelector<HTMLElement>('[role="listbox"]');
    const place = () => {
      const rect = anchor.getBoundingClientRect();
      const bounds = dialog?.getBoundingClientRect();
      const top = viewport?.offsetTop ?? 0;
      const bottom = top + (viewport?.height ?? window.innerHeight);
      const above = rect.top - Math.max(top, bounds?.top ?? top);
      const below = Math.min(bottom, bounds?.bottom ?? bottom) - rect.bottom;
      const height = Math.min(280, (menu?.scrollHeight ?? 0) + 2);
      const up = below < height + 14 && above > below;
      anchor.dataset.side = up ? "top" : "bottom";
      anchor.style.setProperty(
        "--list-space",
        Math.max(0, (up ? above : below) - 14) + "px",
      );
    };
    place();
    window.addEventListener("resize", place);
    window.addEventListener("scroll", place, true);
    viewport?.addEventListener("resize", place);
    viewport?.addEventListener("scroll", place);
    return () => {
      window.removeEventListener("resize", place);
      window.removeEventListener("scroll", place, true);
      viewport?.removeEventListener("resize", place);
      viewport?.removeEventListener("scroll", place);
    };
  }, [open]);
  return control;
}

export function ComboBox({
  id,
  label,
  listLabel,
  items,
  value,
  onChange,
  placeholder,
  icon: Icon = Search,
  disabled = false,
}: Props) {
  const input = useRef<HTMLInputElement>(null);
  const list = useRef<HTMLDivElement>(null);
  const [expanded, setExpanded] = useState(false);
  const [filter, setFilter] = useState("");
  const [active, setActive] = useState("");
  const open = expanded && !disabled;
  const control = useListPlacement(open);
  const selected = items.find((item) => item.id === value);
  const search = normalize(filter);
  const matches = search
    ? items.filter((item) =>
        normalize(
          [
            item.label,
            item.detail,
            item.tag,
            ...(item.tags ?? []),
            item.pendingTag,
          ].join(" "),
        ).includes(search),
      )
    : items;
  const enabled = matches.filter((item) => !item.disabled);
  const index = Math.max(
    0,
    enabled.findIndex((item) => item.id === active),
  );
  const current = enabled[index];
  const listId = id + "-options";
  const activeId = current
    ? listId + "-" + matches.indexOf(current)
    : undefined;
  const LeadingIcon = open ? Search : Icon;

  useLayoutEffect(() => {
    const menu = list.current;
    const row = activeId && document.getElementById(activeId);
    if (!open || !menu || !row) return;
    if (row.offsetTop < menu.scrollTop) menu.scrollTop = row.offsetTop;
    else if (
      row.offsetTop + row.offsetHeight >
      menu.scrollTop + menu.clientHeight
    )
      menu.scrollTop = row.offsetTop + row.offsetHeight - menu.clientHeight;
  }, [activeId, open, filter]);

  function show() {
    if (!open && !disabled) {
      setActive(value);
      setExpanded(true);
    }
  }
  function close() {
    setExpanded(false);
    setFilter("");
  }
  function select(item: Choice) {
    if (item.disabled) return;
    onChange(item.id);
    close();
  }

  return (
    <div ref={control} className="combo">
      <div
        className="combo-control"
        onMouseDown={(e) => {
          if (e.target !== input.current) e.preventDefault();
        }}
        onClick={(e) => {
          if (open && e.target !== input.current) close();
          else {
            input.current?.focus();
            show();
          }
        }}
      >
        <LeadingIcon size={17} aria-hidden="true" />
        <input
          ref={input}
          id={id}
          role="combobox"
          type="text"
          autoComplete="off"
          spellCheck={false}
          aria-label={label}
          aria-autocomplete="list"
          aria-expanded={open}
          aria-controls={open ? listId : undefined}
          aria-activedescendant={open ? activeId : undefined}
          disabled={disabled}
          placeholder={open ? "Buscar…" : placeholder}
          value={open ? filter : (selected?.label ?? "")}
          onFocus={show}
          onBlur={close}
          onChange={(e) => {
            setFilter(e.target.value);
            setActive("");
            setExpanded(true);
          }}
          onKeyDown={(e) => {
            if (e.nativeEvent.isComposing) return;
            if (e.key === "Escape" && open) {
              e.preventDefault();
              e.stopPropagation();
              close();
            } else if (e.key === "ArrowDown" || e.key === "ArrowUp") {
              e.preventDefault();
              if (!open) show();
              else if (enabled.length) {
                const delta = e.key === "ArrowDown" ? 1 : -1;
                setActive(
                  enabled[(index + delta + enabled.length) % enabled.length].id,
                );
              }
            } else if (e.key === "Enter") {
              e.preventDefault();
              if (!open) show();
              else if (current) select(current);
            }
          }}
        />
        {!open && selected?.tag && (
          <span className="combo-tag">{selected.tag}</span>
        )}
        <ChevronDown className="combo-chevron" size={16} aria-hidden="true" />
      </div>
      {!open && selected && <OptionTags item={selected} />}
      {open && (
        <div
          ref={list}
          id={listId}
          className="combo-options"
          role="listbox"
          aria-label={listLabel}
          onMouseDown={(e) => e.preventDefault()}
        >
          {matches.map((item, i) => (
            <div
              key={item.id}
              id={listId + "-" + i}
              role="option"
              aria-selected={item.id === value}
              aria-disabled={item.disabled}
              className={item === current ? "highlighted" : undefined}
              onClick={() => select(item)}
            >
              <div>
                <span>{item.label}</span>
                {item.detail && <small>{item.detail}</small>}
                <OptionTags item={item} />
              </div>
              {item.tag && <span className="combo-tag">{item.tag}</span>}
              {item.id === value && (
                <Check size={16} strokeWidth={2.5} aria-hidden="true" />
              )}
            </div>
          ))}
          {!matches.length && (
            <div role="option" aria-disabled="true" aria-selected="false">
              Nenhum resultado para esta busca.
            </div>
          )}
        </div>
      )}
    </div>
  );
}
