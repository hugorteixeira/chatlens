import { useState } from "react";
import { useQueryClient } from "@tanstack/react-query";
import { Plus, X } from "lucide-react";
import {
  api,
  contactKinds,
  ErrorBox,
  errorText,
  Field,
  useApi,
  useSession,
  useToast,
} from "../lib";
import type { Contact, Page } from "../types";

export function ContactSelect({
  label,
  value,
  onChange,
  name,
  disabled,
  hint,
}: {
  label: string;
  value: string;
  onChange: (value: string) => void;
  name?: string;
  disabled?: boolean;
  hint?: string;
}) {
  const { workspace } = useSession();
  const query = useQueryClient();
  const toast = useToast();
  const contacts = useApi<Page<Contact>>("/contacts?limit=100");
  const [creating, setCreating] = useState(false);
  const [newName, setNewName] = useState("");
  const [newKind, setNewKind] = useState("person");
  const [newNotes, setNewNotes] = useState("");
  const [saving, setSaving] = useState(false);
  const [createError, setCreateError] = useState("");
  const canCreate = !disabled && workspace.role !== "viewer";

  async function createContact() {
    const trimmed = newName.trim();
    if (!trimmed) {
      setCreateError("Informe o nome do contato.");
      return;
    }
    setSaving(true);
    setCreateError("");
    try {
      const created = await api<Contact>("/contacts", {
        method: "POST",
        workspace: workspace.id,
        data: { name: trimmed, kind: newKind, notes: newNotes.trim() },
      });
      await query.invalidateQueries({ queryKey: [workspace.id] });
      onChange(created.id);
      setNewName("");
      setNewKind("person");
      setNewNotes("");
      setCreating(false);
      toast("Contato criado e selecionado.");
    } catch (e) {
      setCreateError(errorText(e));
    } finally {
      setSaving(false);
    }
  }

  return (
    <div className="contact-select-group">
      <Field label={label} hint={hint}>
        <select
          name={name}
          value={value}
          onChange={(e) => onChange(e.target.value)}
          disabled={disabled}
        >
          <option value="">Sem contato</option>
          {contacts.data?.items.map((contact) => (
            <option key={contact.id} value={contact.id}>
              {contact.name}
            </option>
          ))}
        </select>
      </Field>
      <ErrorBox error={contacts.error} />
      {canCreate && !creating && (
        <button
          type="button"
          className="text-button quick-contact-trigger"
          onClick={() => {
            setCreating(true);
            setCreateError("");
          }}
        >
          <Plus size={14} />
          Criar novo contato
        </button>
      )}
      {canCreate && creating && (
        <div className="quick-contact-box">
          <div className="quick-contact-head">
            <strong>Novo contato</strong>
            <button
              type="button"
              className="icon-button"
              aria-label="Cancelar criação de contato"
              onClick={() => setCreating(false)}
              disabled={saving}
            >
              <X size={15} />
            </button>
          </div>
          <div className="form-grid">
            <Field label="Nome do novo contato">
              <input
                value={newName}
                onChange={(e) => setNewName(e.target.value)}
                maxLength={120}
                placeholder="Ex.: Maria Silva"
                disabled={saving}
              />
            </Field>
            <Field label="Tipo do contato">
              <select
                value={newKind}
                onChange={(e) => setNewKind(e.target.value)}
                disabled={saving}
              >
                {Object.entries(contactKinds).map(([k, v]) => (
                  <option key={k} value={k}>
                    {v}
                  </option>
                ))}
              </select>
            </Field>
          </div>
          <Field label="Notas (opcional)">
            <textarea
              rows={2}
              maxLength={5000}
              value={newNotes}
              onChange={(e) => setNewNotes(e.target.value)}
              placeholder="Contexto útil para lembrar ou enviar nas análises."
              disabled={saving}
            />
          </Field>
          <ErrorBox error={createError} />
          <div className="quick-contact-actions">
            <button
              type="button"
              className="button small"
              disabled={saving}
              onClick={() => setCreating(false)}
            >
              Cancelar
            </button>
            <button
              type="button"
              className="button small primary"
              disabled={saving}
              onClick={() => void createContact()}
            >
              {saving ? "Salvando…" : "Criar e vincular"}
            </button>
          </div>
        </div>
      )}
    </div>
  );
}
